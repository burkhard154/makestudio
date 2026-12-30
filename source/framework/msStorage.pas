(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Where Make Studio stores something. Usually in the registry and in the profile of
the user. If there is a file portable.txt beside the program, everything is in
the folder userdata beside it, for example on a stick.

Passwords always stay in the Credential Manager of Windows: they are protected
by the user account and must not travel with the stick.
-----------------------------------------------------------------------------*)

unit msStorage;

interface

const
  // changed values of the same names are also used by version 4
  SettingsKey = 'Software\optimeas\makestudio';

function IsPortable: Boolean;

{ Folders, with a backslash at the end. They are not created }

// Follows the user to other computers, for example extensions
function UserFolder: string;
// Only for this computer, for example logs of runs
function LocalFolder: string;
// For files the user looks at
function DocumentsFolder: string;
// For files which are encrypted for the user. Another user or computer cannot
// read them, so everyone gets an own folder on the stick
function ProtectedFolder: string;

// Creates the folder if necessary
function CanWriteTo(const AFolder: string): Boolean;

{ Settings: texts and whole numbers in sections, '' = the main one }

function ReadSetting(const ASection, AName: string;
  const ADefault: OleVariant): OleVariant;
function ReadSettingText(const ASection, AName: string): string;
procedure WriteSetting(const ASection, AName: string;
  const AValue: OleVariant);
procedure DeleteSetting(const ASection, AName: string);
procedure DeleteSettings(const ASection: string);
function SettingNames(const ASection: string): TArray<string>;

implementation

uses
  Winapi.Windows, Winapi.ShlObj, System.SysUtils, System.Classes,
  System.Variants, System.IOUtils, System.JSON, System.Hash,
  System.Win.Registry;

resourcestring
  stdErrSettings = 'The settings could not be saved in "%s": %s';

const
  PortableFile = 'portable.txt';
  PortableFolder = 'userdata\';
  // of the main settings in the file: Delphi cannot write an empty name
  MainSection = 'general';
  ProgramFolder = 'MakeStudio\';

var
  Portable: Boolean;

function IsPortable: Boolean;
begin
  Result := Portable;
end;

{ Folders }

function Base: string;
begin
  Result := ExtractFilePath(ParamStr(0)) + PortableFolder;
end;

// The environment variables and not the shell: the tests use other folders
function ProfileFolder(const AVariable: string): string;
begin
  Result := IncludeTrailingPathDelimiter(GetEnvironmentVariable(AVariable)) +
    ProgramFolder;
end;

function UserFolder: string;
begin
  if Portable then
    Result := Base
  else
    Result := ProfileFolder('APPDATA');
end;

function LocalFolder: string;
begin
  if Portable then
    Result := Base + 'local\'
  else
    Result := ProfileFolder('LOCALAPPDATA');
end;

function DocumentsFolder: string;
var
  Path: array [0 .. MAX_PATH] of Char;
begin
  if Portable then
    Exit(Base + 'documents\');
  if Failed(SHGetFolderPath(0, CSIDL_COMMON_DOCUMENTS, 0, 0, Path)) then
    Exit(LocalFolder);
  Result := IncludeTrailingPathDelimiter(Path) + ProgramFolder;
end;

function ProtectedFolder: string;
begin
  Result := UserFolder;
  if Portable then
    Result := Result + 'protected\' + THashSHA2.GetHashString
      (AnsiUpperCase(GetEnvironmentVariable('COMPUTERNAME') + '|' +
      GetEnvironmentVariable('USERDOMAIN') + '\' +
      GetEnvironmentVariable('USERNAME'))).Substring(0, 16) + '\';
end;

function CanWriteTo(const AFolder: string): Boolean;
var
  Handle: THandle;
begin
  if not ForceDirectories(AFolder) then
    Exit(False);
  Handle := CreateFile(PChar(IncludeTrailingPathDelimiter(AFolder) + 'test.' +
    IntToStr(GetCurrentProcessId)), GENERIC_WRITE, 0, nil, CREATE_ALWAYS,
    FILE_ATTRIBUTE_TEMPORARY or FILE_FLAG_DELETE_ON_CLOSE, 0);
  Result := Handle <> INVALID_HANDLE_VALUE;
  if Result then
    CloseHandle(Handle);
end;

// Settings in userdata\settings.json: {"section": {"name": "value"}}

function SettingsFile: string;
begin
  Result := Base + 'settings.json';
end;

const
  // another program, for example a virus scanner, can use the file for a moment
  Attempts = 40;
  AttemptDelay = 50;

// Raises an exception if the file exists, but cannot be opened
function ReadSettingsFile: TBytes;
var
  Attempt: Integer;
begin
  Result := nil;
  for Attempt := 1 to Attempts do
    try
      if FileExists(SettingsFile) then
        Result := TFile.ReadAllBytes(SettingsFile);
      Exit;
    except
      on E: Exception do
      begin
        if Attempt = Attempts then
          raise;
        Sleep(AttemptDelay);
      end;
    end;
end;

procedure ReplaceSettingsFile(const ANewFile: string);
var
  Attempt: Integer;
begin
  for Attempt := 1 to Attempts do
  begin
    if MoveFileEx(PChar(ANewFile), PChar(SettingsFile),
      MOVEFILE_REPLACE_EXISTING or MOVEFILE_WRITE_THROUGH) then
      Exit;
    // write-protected: waiting does not help
    if (Attempt = Attempts) or (GetFileAttributes(PChar(SettingsFile)) and
      FILE_ATTRIBUTE_READONLY <> 0) and FileExists(SettingsFile) then
      RaiseLastOSError(ERROR_ACCESS_DENIED);
    Sleep(AttemptDelay);
  end;
end;

// nil = there is no file or it is damaged
function LoadSettings: TJSONObject;
var
  Value: TJSONValue;
begin
  Value := nil;
  try
    Value := TJSONObject.ParseJSONValue(TEncoding.UTF8.GetString
      (ReadSettingsFile));
  except
    on E: EEncodingError do
      Value := nil;
    on E: EJSONException do
      Value := nil;
  end;
  if Value is TJSONObject then
    Exit(TJSONObject(Value));
  Value.Free;
  Result := nil;
end;

// Like in the registry, upper and lower case are the same
function FindPair(AObject: TJSONObject; const AName: string): TJSONPair;
var
  Pair: TJSONPair;
begin
  Result := nil;
  if AObject <> nil then
    for Pair in AObject do
      if AnsiSameText(Pair.JsonString.Value, AName) then
        Exit(Pair);
end;

function SectionName(const ASection: string): string;
begin
  Result := ASection;
  if Result = '' then
    Result := MainSection;
end;

function FindSection(ASettings: TJSONObject; const ASection: string)
  : TJSONObject;
var
  Pair: TJSONPair;
begin
  Pair := FindPair(ASettings, SectionName(ASection));
  if (Pair <> nil) and (Pair.JsonValue is TJSONObject) then
    Result := TJSONObject(Pair.JsonValue)
  else
    Result := nil;
end;

procedure RemovePair(AObject: TJSONObject; APair: TJSONPair);
begin
  if APair <> nil then
    AObject.RemovePair(APair.JsonString.Value).Free;
end;

type
  TChange = reference to procedure(ASettings: TJSONObject);

// Several programs can run at the same time. Without the lock the changes of
// another one could get lost, so nothing is saved then
function LockSettings: THandle;
const
  MaxWait = 30000;
var
  Error: DWORD;
begin
  Result := CreateMutex(nil, False, PChar('MakeStudio-' + THashSHA2.GetHashString
    (AnsiLowerCase(SettingsFile)).Substring(0, 32)));
  Error := GetLastError;
  if Result <> 0 then
  begin
    case WaitForSingleObject(Result, MaxWait) of
      // abandoned: the other program was ended, the file is always complete
      WAIT_OBJECT_0, WAIT_ABANDONED:
        Exit;
      WAIT_TIMEOUT:
        Error := WAIT_TIMEOUT;
    else
      Error := GetLastError;
    end;
    CloseHandle(Result);
  end;
  raise EInOutError.CreateFmt(stdErrSettings, [SettingsFile,
    SysErrorMessage(Error)]);
end;

procedure ChangeSettings(AChange: TChange);
var
  Mutex: THandle;
  Settings: TJSONObject;
  Temp: string;
begin
  Mutex := LockSettings;
  try
    Settings := LoadSettings;
    try
      try
        ForceDirectories(Base);
        if Settings = nil then
        begin
          // nobody should lose a file which was edited by hand
          if FileExists(SettingsFile) then
            TFile.Copy(SettingsFile, SettingsFile + '.damaged', True);
          Settings := TJSONObject.Create;
        end;
        AChange(Settings);
        Temp := SettingsFile + '.' + IntToStr(GetCurrentProcessId);
        TFile.WriteAllBytes(Temp, TEncoding.UTF8.GetBytes(Settings.Format(2)));
        try
          ReplaceSettingsFile(Temp);
        except
          System.SysUtils.DeleteFile(Temp);
          raise;
        end;
      except
        on E: Exception do
          raise EInOutError.CreateFmt(stdErrSettings, [SettingsFile,
            E.Message]);
      end;
    finally
      Settings.Free;
    end;
  finally
    ReleaseMutex(Mutex);
    CloseHandle(Mutex);
  end;
end;

{ Registry }

function RegistryKey(const ASection: string): string;
begin
  Result := SettingsKey;
  if ASection <> '' then
    Result := Result + '\' + ASection;
end;

function IsNumber(const AValue: OleVariant): Boolean;
begin
  Result := VarIsOrdinal(AValue);
end;

function ReadSetting(const ASection, AName: string;
  const ADefault: OleVariant): OleVariant;
var
  Reg: TRegistry;
  Settings: TJSONObject;
  Pair: TJSONPair;
begin
  Result := ADefault;
  if Portable then
  begin
    Settings := LoadSettings;
    try
      Pair := FindPair(FindSection(Settings, ASection), AName);
      if Pair <> nil then
        if Pair.JsonValue is TJSONNumber then
          Result := StrToIntDef(Pair.JsonValue.Value, 0)
        else if Pair.JsonValue is TJSONString then
          Result := Pair.JsonValue.Value;
    finally
      Settings.Free;
    end;
    Exit;
  end;
  Reg := TRegistry.Create(KEY_READ);
  try
    Reg.RootKey := HKEY_CURRENT_USER;
    if Reg.OpenKeyReadOnly(RegistryKey(ASection)) then
      case Reg.GetDataType(AName) of
        rdString, rdExpandString:
          Result := Reg.ReadString(AName);
        rdInteger:
          Result := Reg.ReadInteger(AName);
      end;
  finally
    Reg.Free;
  end;
end;

function ReadSettingText(const ASection, AName: string): string;
begin
  Result := VarToStr(ReadSetting(ASection, AName, ''));
end;

procedure WriteSetting(const ASection, AName: string;
  const AValue: OleVariant);
var
  Reg: TRegistry;
  Value: OleVariant;
begin
  if Portable then
  begin
    Value := AValue;
    ChangeSettings(
      procedure(ASettings: TJSONObject)
      var
        Section: TJSONObject;
      begin
        Section := FindSection(ASettings, ASection);
        if Section = nil then
        begin
          RemovePair(ASettings, FindPair(ASettings, SectionName(ASection)));
          Section := TJSONObject.Create;
          ASettings.AddPair(SectionName(ASection), Section);
        end;
        RemovePair(Section, FindPair(Section, AName));
        if IsNumber(Value) then
          Section.AddPair(AName, TJSONNumber.Create(Integer(Value)))
        else
          Section.AddPair(AName, VarToStr(Value));
      end);
    Exit;
  end;
  Reg := TRegistry.Create;
  try
    Reg.RootKey := HKEY_CURRENT_USER;
    if not Reg.OpenKey(RegistryKey(ASection), True) then
      raise EInOutError.CreateFmt(stdErrSettings, [RegistryKey(ASection),
        Reg.LastErrorMsg]);
    if IsNumber(AValue) then
      Reg.WriteInteger(AName, AValue)
    else
      Reg.WriteString(AName, VarToStr(AValue));
  finally
    Reg.Free;
  end;
end;

procedure DeleteSetting(const ASection, AName: string);
var
  Reg: TRegistry;
begin
  if VarIsNull(ReadSetting(ASection, AName, Null)) then
    Exit;
  if Portable then
  begin
    ChangeSettings(
      procedure(ASettings: TJSONObject)
      var
        Section: TJSONObject;
      begin
        Section := FindSection(ASettings, ASection);
        RemovePair(Section, FindPair(Section, AName));
      end);
    Exit;
  end;
  Reg := TRegistry.Create;
  try
    Reg.RootKey := HKEY_CURRENT_USER;
    if Reg.OpenKey(RegistryKey(ASection), False) then
      Reg.DeleteValue(AName);
  finally
    Reg.Free;
  end;
end;

procedure DeleteSettings(const ASection: string);
var
  Reg: TRegistry;
begin
  if (ASection = '') or (SettingNames(ASection) = nil) then
    Exit;
  if Portable then
  begin
    ChangeSettings(
      procedure(ASettings: TJSONObject)
      begin
        RemovePair(ASettings, FindPair(ASettings, ASection));
      end);
    Exit;
  end;
  Reg := TRegistry.Create;
  try
    Reg.RootKey := HKEY_CURRENT_USER;
    Reg.DeleteKey(RegistryKey(ASection));
  finally
    Reg.Free;
  end;
end;

function SettingNames(const ASection: string): TArray<string>;
var
  Reg: TRegistry;
  Names: TStringList;
  Settings, Section: TJSONObject;
  Pair: TJSONPair;
begin
  Result := nil;
  if Portable then
  begin
    Settings := LoadSettings;
    try
      Section := FindSection(Settings, ASection);
      if Section <> nil then
        for Pair in Section do
          Result := Result + [Pair.JsonString.Value];
    finally
      Settings.Free;
    end;
    Exit;
  end;
  Names := TStringList.Create;
  Reg := TRegistry.Create(KEY_READ);
  try
    Reg.RootKey := HKEY_CURRENT_USER;
    if Reg.OpenKeyReadOnly(RegistryKey(ASection)) then
      Reg.GetValueNames(Names);
    Result := Names.ToStringArray;
  finally
    Reg.Free;
    Names.Free;
  end;
end;

initialization

Portable := FileExists(ExtractFilePath(ParamStr(0)) + PortableFile);

end.
