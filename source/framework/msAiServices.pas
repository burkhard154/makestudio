(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

AI services of the user: name, address, model and key. The scripts only contain
the name. See doc/ai.md.
-----------------------------------------------------------------------------*)

unit msAiServices;

interface

uses
  System.SysUtils;

type
  // Messages API of Claude, or Chat Completions of OpenAI and compatible ones
  TAiKind = (akClaude, akOpenAI);

  TAiService = record
    Name: string;
    Kind: TAiKind;
    Address: string; // without the path of the interface
    Model: string;
    HasKey: Boolean;
    IsFromEnvironment: Boolean;
  end;

  TAiSettings = record
    Services: TArray<TAiService>;
    Default: string;
    Limit: Integer; // requests of one run
    function Find(const AName: string; out AService: TAiService): Boolean;
  end;

  EAiError = class(Exception);

const
  ClaudeName = 'claude';
  ClaudeAddress = 'https://api.anthropic.com';
  ClaudeModel = 'claude-opus-5-6';
  OpenAIName = 'openai';
  OpenAIAddress = 'https://api.openai.com/v1';
  DefaultAiLimit = 100;
  MaxAiLimit = 1000000;

  // One service for build servers, it is the default there. Its key is
  // MAKESTUDIO_SECRET_AI_<NAME>
  AiServiceEnvironment = 'MAKESTUDIO_AI_SERVICE';
  AiAddressEnvironment = 'MAKESTUDIO_AI_ADDRESS';
  AiModelEnvironment = 'MAKESTUDIO_AI_MODEL';

function LoadAiSettings: TAiSettings;
// Checks and completes the values which were entered
procedure CheckAiName(const AName: string);
procedure CheckAiAddress(var AService: TAiService);
procedure CheckAiService(var AService: TAiService);
procedure CheckAiKey(const AKey: string);
// The same interface at the same address
function IsSameAiAddress(const A, B: TAiService): Boolean;
// Adds or replaces it. The first one becomes the default. AKeepKey: an empty
// key means the stored one, but only if the address is still the same
procedure SaveAiService(const AService: TAiService; const AKey: string;
  AKeepKey: Boolean = False);
// False if there is none with this name
function RemoveAiService(const AName: string): Boolean;
procedure SetDefaultAiService(const AName: string);
procedure SetAiLimit(ALimit: Integer);

// Empty name: the default. Raises an exception if it is not set up. No other
// one is used instead
function GetAiService(const AName: string): TAiService;
// Name of the password
function AiKeyName(const AName: string): string;
// Empty if the service does not need one. It is not shown from now on
function ReadAiKey(const AService: TAiService): string;
function HasAiKey(const AService: TAiService): Boolean;

resourcestring
  stdErrAiName = '"%s" is not a possible name of an AI service. Letters, ' +
    'digits, "-" and "_" are possible';
  stdErrAiAddress = '"%s" is not a possible address of an AI service, for ' +
    'example https://example.com/v1';
  stdErrAiHttp = 'The address "%s" must begin with https://. Without ' +
    'encryption only this computer and the own network are possible';
  stdErrAiModel = 'The service "%s" needs the name of a model';
  stdErrAiKey = 'The key contains characters which are not possible';
  stdErrAiKeyMissing = 'The key of the AI service "%s" is missing. Store it ' +
    'with Extra / AI services or "ms /ai add %0:s"';
  stdErrAiLimit = 'The limit must be a number from 1 to %d';
  stdErrAiNone = 'No AI service is set up on this computer, see ' +
    'Extra / AI services or "ms /ai"';
  stdErrAiNoDefault = 'No AI service is the default. Choose one with ' +
    'Extra / AI services or "ms /ai default <name>", or name it in the script with "service:"';
  stdErrAiUnknown = 'The AI service "%s" is not set up on this computer, see ' +
    'Extra / AI services or "ms /ai"';
  stdErrAiSettings = 'The AI services cannot be read from "%s": %s';

implementation

uses
  Winapi.Windows, System.StrUtils, System.IOUtils, System.JSON, System.Types,
  System.Net.URLClient, msSecrets, msApproval;

{ TAiSettings }

function TAiSettings.Find(const AName: string;
  out AService: TAiService): Boolean;
var
  S: TAiService;
begin
  AService := System.Default (TAiService); // there is a field "Default" too
  for S in Services do
    if SameText(S.Name, AName) then
    begin
      AService := S;
      Exit(True);
    end;
  Result := False;
end;

{ Checks }

procedure CheckAiName(const AName: string);
var
  C: Char;
begin
  if (AName = '') or (Length(AName) > 50) then
    raise EAiError.CreateFmt(stdErrAiName, [AName]);
  for C in AName do
    if not CharInSet(C, ['A' .. 'Z', 'a' .. 'z', '0' .. '9', '-', '_']) then
      raise EAiError.CreateFmt(stdErrAiName, [AName]);
end;

// This computer or the own network
function IsLocalHost(const AHost: string): Boolean;
var
  Host, Part: string;
  Parts: TArray<string>;
  Numbers: TArray<Integer>;
  N: Integer;
begin
  Host := AHost.ToLower.Trim(['[', ']']);
  if Host.Contains(':') then // IPv6
    Exit((Host = '::1') or Host.StartsWith('fe80:') or
      Host.StartsWith('fc') or Host.StartsWith('fd'));
  // a name like 10.example.com is not an address
  Parts := Host.Split(['.']);
  Numbers := nil;
  for Part in Parts do
    if (Part <> '') and CharInSet(Part[1], ['0' .. '9']) and
      TryStrToInt(Part, N) and (N < 256) then
      Numbers := Numbers + [N];
  if (Length(Parts) = 4) and (Length(Numbers) = 4) then
    Exit((Numbers[0] in [10, 127]) or
      (Numbers[0] = 192) and (Numbers[1] = 168) or
      (Numbers[0] = 172) and (Numbers[1] in [16 .. 31]) or
      (Numbers[0] = 169) and (Numbers[1] = 254));
  Result := (Host <> '') and (Length(Parts) = 1) and (Numbers = nil) or
    Host.EndsWith('.local') or Host.EndsWith('.lan') or
    Host.EndsWith('.internal');
end;

function RemoveEnd(const AText, AEnd: string): string;
begin
  Result := AText.TrimRight(['/']);
  if EndsText(AEnd, Result) then
    Result := Copy(Result, 1, Length(Result) - Length(AEnd)).TrimRight(['/']);
end;

procedure CheckAiAddress(var AService: TAiService);
var
  URI: TURI;
  C: Char;
begin
  AService.Address := Trim(AService.Address);
  if AService.Address = '' then
    if AService.Kind = akClaude then
      AService.Address := ClaudeAddress
    else if SameText(AService.Name, OpenAIName) then
      AService.Address := OpenAIAddress;
  // the address of the documentation often contains the complete path
  if AService.Kind = akClaude then
    AService.Address := RemoveEnd(RemoveEnd(AService.Address, '/messages'),
      '/v1')
  else
    AService.Address := RemoveEnd(AService.Address, '/chat/completions');
  for C in AService.Address do
    if (C <= ' ') or (C > '~') or CharInSet(C, ['"', '\', '@', '?', '#']) then
      raise EAiError.CreateFmt(stdErrAiAddress, [AService.Address]);
  try
    URI := TURI.Create(AService.Address);
  except
    on Exception do
      URI := Default (TURI);
  end;
  if (URI.Host = '') or not MatchText(URI.Scheme, ['http', 'https']) then
    raise EAiError.CreateFmt(stdErrAiAddress, [AService.Address]);
  if SameText(URI.Scheme, 'http') and not IsLocalHost(URI.Host) then
    raise EAiError.CreateFmt(stdErrAiHttp, [AService.Address]);
end;

procedure CheckAiService(var AService: TAiService);
begin
  CheckAiName(AService.Name);
  CheckAiAddress(AService);
  AService.Model := Trim(AService.Model);
  if (AService.Model = '') and (AService.Kind = akClaude) then
    AService.Model := ClaudeModel;
  if AService.Model = '' then
    raise EAiError.CreateFmt(stdErrAiModel, [AService.Name]);
  if AService.Kind = akClaude then
    AService.HasKey := True;
end;

// It becomes a part of the request
procedure CheckAiKey(const AKey: string);
var
  C: Char;
begin
  for C in AKey do
    if (C <= ' ') or (C > '~') then
      raise EAiError.Create(stdErrAiKey);
end;

{ File. It is encrypted for the user: a program which can only write files
  cannot redirect the texts and the key to another address }

function SettingsFilename: string;
begin
  Result := IncludeTrailingPathDelimiter(System.SysUtils.
    GetEnvironmentVariable('APPDATA')) + 'MakeStudio\ai-services.dat';
end;

function LoadFile: TAiSettings;
var
  Json, Item: TJSONValue;
  S: TAiService;
  Kind: string;
begin
  Result := Default (TAiSettings);
  Result.Limit := DefaultAiLimit;
  if not FileExists(SettingsFilename) then
    Exit;
  Json := nil;
  try
    try
      Json := TJSONObject.ParseJSONValue(TEncoding.UTF8.GetString
        (CryptForUser(TFile.ReadAllBytes(SettingsFilename), False)));
      if not(Json is TJSONObject) then
        raise EAiError.Create('JSON');
      Result.Default := Json.GetValue<string>('default');
      Result.Limit := Json.GetValue<Integer>('limit');
      for Item in Json.GetValue<TJSONArray>('services') do
      begin
        S := Default (TAiService);
        S.Name := Item.GetValue<string>('name');
        Kind := Item.GetValue<string>('interface');
        if Kind = 'openai' then
          S.Kind := akOpenAI
        else if Kind <> 'claude' then
          raise EAiError.Create(Kind);
        S.Address := Item.GetValue<string>('address');
        S.Model := Item.GetValue<string>('model');
        S.HasKey := Item.GetValue<Boolean>('key');
        Result.Services := Result.Services + [S];
      end;
    except
      on E: Exception do
        raise EAiError.CreateFmt(stdErrAiSettings, [SettingsFilename,
          E.Message]);
    end;
  finally
    Json.Free;
  end;
end;

procedure SaveFile(const ASettings: TAiSettings);
const
  Kinds: array [TAiKind] of string = ('claude', 'openai');
var
  Json, Item: TJSONObject;
  List: TJSONArray;
  S: TAiService;
  Temp: string;
begin
  Json := TJSONObject.Create;
  try
    Json.AddPair('default', ASettings.Default);
    Json.AddPair('limit', TJSONNumber.Create(ASettings.Limit));
    List := TJSONArray.Create;
    Json.AddPair('services', List);
    for S in ASettings.Services do
    begin
      Item := TJSONObject.Create;
      List.AddElement(Item);
      Item.AddPair('name', S.Name);
      Item.AddPair('interface', Kinds[S.Kind]);
      Item.AddPair('address', S.Address);
      Item.AddPair('model', S.Model);
      Item.AddPair('key', TJSONBool.Create(S.HasKey));
    end;
    ForceDirectories(ExtractFileDir(SettingsFilename));
    Temp := SettingsFilename + '.' + IntToStr(GetCurrentProcessId);
    TFile.WriteAllBytes(Temp, CryptForUser(TEncoding.UTF8.GetBytes
      (Json.ToJSON), True));
    if not MoveFileEx(PChar(Temp), PChar(SettingsFilename),
      MOVEFILE_REPLACE_EXISTING) then
    begin
      System.SysUtils.DeleteFile(Temp);
      RaiseLastOSError;
    end;
  finally
    Json.Free;
  end;
end;

{ Services }

function LoadAiSettings: TAiSettings;
var
  S, Other: TAiService;
  Services: TArray<TAiService>;
begin
  Result := LoadFile;
  S := Default (TAiService);
  S.Name := System.SysUtils.GetEnvironmentVariable(AiServiceEnvironment);
  if S.Name = '' then
    Exit;
  S.IsFromEnvironment := True;
  S.Address := System.SysUtils.GetEnvironmentVariable(AiAddressEnvironment);
  S.Model := System.SysUtils.GetEnvironmentVariable(AiModelEnvironment);
  if not SameText(S.Name, ClaudeName) then
    S.Kind := akOpenAI;
  S.HasKey := System.SysUtils.GetEnvironmentVariable
    (GetSecretEnvironmentName(SecretEnvironment, AiKeyName(S.Name))) <> '';
  CheckAiService(S);
  Services := [S];
  for Other in Result.Services do
    if not SameText(Other.Name, S.Name) then
      Services := Services + [Other];
  Result.Services := Services;
  Result.Default := S.Name;
end;

function Without(const AServices: TArray<TAiService>; const AName: string)
  : TArray<TAiService>;
var
  S: TAiService;
begin
  Result := nil;
  for S in AServices do
    if not SameText(S.Name, AName) then
      Result := Result + [S];
end;

function IsSameAiAddress(const A, B: TAiService): Boolean;
var
  Other: TAiService;
begin
  Other := B;
  try
    CheckAiAddress(Other);
  except
    on EAiError do
      Exit(False);
  end;
  Result := (A.Kind = B.Kind) and (A.Address = Other.Address);
end;

procedure SaveAiService(const AService: TAiService; const AKey: string;
  AKeepKey: Boolean);
var
  Settings: TAiSettings;
  Old: TAiService;
  IsOld: Boolean;
  I: Integer;
begin
  Settings := LoadFile;
  IsOld := Settings.Find(AService.Name, Old);
  AKeepKey := AKeepKey and IsOld and (AKey = '') and AService.HasKey and
    Old.HasKey and IsSameAiAddress(Old, AService);
  if IsOld then
    for I := 0 to High(Settings.Services) do
    begin
      if SameText(Settings.Services[I].Name, AService.Name) then
        Settings.Services[I] := AService;
    end
  else
    Settings.Services := Settings.Services + [AService];
  if Settings.Default = '' then
    Settings.Default := AService.Name;

  // the old key must never be sent to the new address
  if not AKeepKey then
    DeleteSecret(AiKeyName(AService.Name));
  SaveFile(Settings);
  if AKey <> '' then
    WriteSecret(AiKeyName(AService.Name), '', AKey);
end;

function RemoveAiService(const AName: string): Boolean;
var
  Settings: TAiSettings;
  Old: TAiService;
begin
  Settings := LoadFile;
  Result := Settings.Find(AName, Old);
  if not Result then
    Exit;
  Settings.Services := Without(Settings.Services, AName);
  // another one is only used after the user has chosen it
  if SameText(Settings.Default, AName) then
    Settings.Default := '';
  SaveFile(Settings);
  DeleteSecret(AiKeyName(Old.Name));
end;

procedure SetDefaultAiService(const AName: string);
var
  Settings: TAiSettings;
  S: TAiService;
begin
  Settings := LoadFile;
  if not Settings.Find(AName, S) then
    raise EAiError.CreateFmt(stdErrAiUnknown, [AName]);
  Settings.Default := S.Name;
  SaveFile(Settings);
end;

procedure SetAiLimit(ALimit: Integer);
var
  Settings: TAiSettings;
begin
  if (ALimit < 1) or (ALimit > MaxAiLimit) then
    raise EAiError.CreateFmt(stdErrAiLimit, [MaxAiLimit]);
  Settings := LoadFile;
  Settings.Limit := ALimit;
  SaveFile(Settings);
end;

function GetAiService(const AName: string): TAiService;
var
  Settings: TAiSettings;
  Name: string;
begin
  Settings := LoadAiSettings;
  Name := Trim(AName);
  if Name = '' then
    Name := Settings.Default;
  if (Name = '') and (Settings.Services = nil) then
      raise EAiError.Create(stdErrAiNone);
  if Name = '' then
    raise EAiError.Create(stdErrAiNoDefault);
  if not Settings.Find(Name, Result) then
    raise EAiError.CreateFmt(stdErrAiUnknown, [Name]);
end;

function AiKeyName(const AName: string): string;
begin
  Result := 'ai/' + AName;
end;

function HasAiKey(const AService: TAiService): Boolean;
begin
  Result := IsSecretStored(AiKeyName(AService.Name));
end;

function ReadAiKey(const AService: TAiService): string;
var
  Secret: TSecret;
begin
  Result := '';
  if not AService.HasKey then
    Exit;
  // a stored key is only for the address it was stored with
  if ReadSecret(AiKeyName(AService.Name), Secret) and
    (Secret.IsFromEnvironment or not AService.IsFromEnvironment) then
    Result := Trim(Secret.Password);
  if Result = '' then
    raise EAiError.CreateFmt(stdErrAiKeyMissing, [AService.Name]);
  CheckAiKey(Result);
end;

end.
