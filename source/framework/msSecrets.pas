(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Passwords in the Windows Credential Manager, and removing them from everything
that is shown or saved. See doc/script-format.md.
-----------------------------------------------------------------------------*)

unit msSecrets;

interface

uses
  System.SysUtils;

const
  // Scripts can only read entries with this prefix
  SecretPrefix = 'MakeStudio/';
  // Environment variables for build servers, they have priority
  SecretEnvironment = 'MAKESTUDIO_SECRET_';
  SecretUserEnvironment = 'MAKESTUDIO_USER_';

  SecretMask = '***';
  // shorter ones are too often part of another word
  MinSecretLength = 4;

type
  TSecret = record
    User: string; // can be empty
    Password: string;
    IsFromEnvironment: Boolean;
  end;

procedure CheckSecretName(const AName: string);
// False if there is no entry. The password is not shown from now on
function ReadSecret(const AName: string; out ASecret: TSecret): Boolean;
function IsSecretStored(const AName: string): Boolean;
procedure WriteSecret(const AName, AUser, APassword: string);
// Only entries of Windows, no environment variables
function HasSecretEntry(const AName: string): Boolean;
function GetSecretUser(const AName: string): string;
procedure ChangeSecretUser(const AName, AUser: string);
// False if there is no entry
function DeleteSecret(const AName: string): Boolean;
function ListSecrets: TArray<string>;
function GetSecretEnvironmentName(const APrefix, AName: string): string;

// Replaces all passwords that were read since the start of Make Studio
function MaskSecrets(const AText: string): string;
function ContainsSecret(const AText: string): Boolean;
// ReadSecret does this itself
procedure HideSecret(const APassword: string);

// Passwords for the next external program (ExecCmdLine). They are only
// environment variables while it runs
procedure ClearProgramSecrets;
procedure AddProgramSecret(const AName, AValue: string);
procedure RunWithProgramSecrets(const ARun: TProc);

resourcestring
  stdErrSecretName = '"%s" is not a possible name of a password';
  stdErrSecretEmpty = 'The password is empty';
  stdErrSecretLength = 'The password is too long, %d characters are possible';
  stdErrSecretRead = 'The password "%s" cannot be read: %s';
  stdErrSecretNotStored = 'The password "%s" is not stored';

implementation

uses
  Winapi.Windows, Winapi.WinCred, System.Generics.Collections;

const
  ERROR_NOT_FOUND = 1168; // is missing in Winapi.Windows

type
  PCredentials = ^TCredentials;
  TCredentials = array [0 .. MaxInt div SizeOf(PCredential) - 1]
    of PCredential;

var
  Hidden: TArray<string>; // the longest first
  ProgramSecrets: TArray<TPair<string, string>>;

{ Windows Credential Manager }

procedure CheckSecretName(const AName: string);
var
  C: Char;
begin
  if (AName = '') or (AName <> Trim(AName)) or (Length(AName) > 200) then
    raise Exception.CreateFmt(stdErrSecretName, [AName]);
  // variables are not replaced here, "*" is a wildcard of Windows
  for C in AName do
    if (C < ' ') or CharInSet(C, ['%', '"', '*', '?']) then
      raise Exception.CreateFmt(stdErrSecretName, [AName]);
end;

function GetSecretEnvironmentName(const APrefix, AName: string): string;
var
  I: Integer;
begin
  Result := UpperCase(AName);
  for I := 1 to Length(Result) do
    if not CharInSet(Result[I], ['A' .. 'Z', '0' .. '9']) then
      Result[I] := '_';
  Result := APrefix + Result;
end;

function FindEntry(const AName: string; out ASecret: TSecret): Boolean;
var
  Entry: PCredential;
  Error: Cardinal;
begin
  ASecret := Default (TSecret);
  Entry := nil;
  if not CredRead(PWideChar(SecretPrefix + AName), CRED_TYPE_GENERIC, 0,
    Entry) then
  begin
    Error := GetLastError;
    if Error = ERROR_NOT_FOUND then
      Exit(False);
    // for example if the user is signed in over the network
    raise Exception.CreateFmt(stdErrSecretRead, [AName,
      SysErrorMessage(Error)]);
  end;
  try
    SetString(ASecret.Password, PWideChar(Entry.CredentialBlob),
      Entry.CredentialBlobSize div SizeOf(WideChar));
    if Entry.UserName <> nil then
      ASecret.User := Entry.UserName;
  finally
    CredFree(Entry);
  end;
  Result := ASecret.Password <> '';
end;

function FindSecret(const AName: string; out ASecret: TSecret): Boolean;
begin
  ASecret := Default (TSecret);
  CheckSecretName(AName);
  ASecret.Password := System.SysUtils.GetEnvironmentVariable
    (GetSecretEnvironmentName(SecretEnvironment, AName));
  if ASecret.Password <> '' then
  begin
    ASecret.User := System.SysUtils.GetEnvironmentVariable
      (GetSecretEnvironmentName(SecretUserEnvironment, AName));
    ASecret.IsFromEnvironment := True;
    Exit(True);
  end;

  Result := FindEntry(AName, ASecret);
end;

function ReadSecret(const AName: string; out ASecret: TSecret): Boolean;
begin
  Result := FindSecret(AName, ASecret);
  if Result then
    HideSecret(ASecret.Password);
end;

function IsSecretStored(const AName: string): Boolean;
var
  Secret: TSecret;
begin
  try
    Result := FindSecret(AName, Secret);
  except
    on Exception do
      Result := False;
  end;
end;

procedure WriteSecret(const AName, AUser, APassword: string);
var
  Entry: CREDENTIALW;
  Target: string;
begin
  CheckSecretName(AName);
  if APassword = '' then
    raise Exception.Create(stdErrSecretEmpty);
  if Length(APassword) * SizeOf(Char) > CRED_MAX_CREDENTIAL_BLOB_SIZE then
    raise Exception.CreateFmt(stdErrSecretLength,
      [CRED_MAX_CREDENTIAL_BLOB_SIZE div SizeOf(Char)]);
  Target := SecretPrefix + AName;
  Entry := Default (CREDENTIALW);
  Entry.&Type := CRED_TYPE_GENERIC;
  Entry.TargetName := PWideChar(Target);
  Entry.UserName := PWideChar(AUser);
  Entry.CredentialBlob := PByte(PWideChar(APassword));
  Entry.CredentialBlobSize := Length(APassword) * SizeOf(Char);
  Entry.Persist := CRED_PERSIST_LOCAL_MACHINE; // not on other computers
  Win32Check(CredWrite(PCredential(@Entry), 0));
end;

function HasSecretEntry(const AName: string): Boolean;
var
  Secret: TSecret;
begin
  Result := FindEntry(AName, Secret);
end;

function GetSecretUser(const AName: string): string;
var
  Secret: TSecret;
begin
  FindEntry(AName, Secret);
  Result := Secret.User;
end;

procedure ChangeSecretUser(const AName, AUser: string);
var
  Secret: TSecret;
begin
  if not FindEntry(AName, Secret) then
    raise Exception.CreateFmt(stdErrSecretNotStored, [AName]);
  WriteSecret(AName, AUser, Secret.Password);
end;

function DeleteSecret(const AName: string): Boolean;
begin
  CheckSecretName(AName);
  Result := CredDelete(PWideChar(SecretPrefix + AName), CRED_TYPE_GENERIC, 0);
  if not Result and (GetLastError <> ERROR_NOT_FOUND) then
    RaiseLastOSError;
end;

function ListSecrets: TArray<string>;
var
  Count: DWORD;
  Entries: PCredentials;
  I: Integer;
begin
  Result := nil;
  Entries := nil;
  if not CredEnumerate(PWideChar(SecretPrefix + '*'), 0, Count,
    PPCredential(Entries)) then
  begin
    if GetLastError <> ERROR_NOT_FOUND then
      RaiseLastOSError;
    Exit;
  end;
  try
    for I := 0 to Integer(Count) - 1 do
      if Entries[I].&Type = CRED_TYPE_GENERIC then
        Result := Result + [Copy(string(Entries[I].TargetName),
          Length(SecretPrefix) + 1)];
  finally
    CredFree(Entries);
  end;
  TArray.Sort<string>(Result);
end;

{ Hide }

procedure HideSecret(const APassword: string);

  procedure Add(const S: string);
  var
    I: Integer;
  begin
    if S = '' then
      Exit;
    I := 0;
    while (I < Length(Hidden)) and (Length(Hidden[I]) >= Length(S)) do
    begin
      if Hidden[I] = S then
        Exit;
      Inc(I);
    end;
    Insert(S, Hidden, I);
  end;

  // Other programs print special characters in one of these character sets,
  // the logbook then shows them as ANSI
  procedure AddOutput(const S: string; ACodePage: Integer);
  var
    Encoding: TEncoding;
  begin
    Encoding := TEncoding.GetEncoding(ACodePage);
    try
      Add(TEncoding.ANSI.GetString(Encoding.GetBytes(S)));
    finally
      Encoding.Free;
    end;
  end;

var
  Lines: TArray<string>;
  Line: string;
  HasLongLine: Boolean;
begin
  Add(APassword);
  // The output of programs is processed line by line. Short lines are left out,
  // for example a bracket, but only if the others are enough to recognize it
  Lines := APassword.Split([#13, #10], TStringSplitOptions.ExcludeEmpty);
  HasLongLine := False;
  for Line in Lines do
    HasLongLine := HasLongLine or (Length(Line) >= MinSecretLength);
  for Line in Lines do
    if not HasLongLine or (Length(Line) >= MinSecretLength) then
    begin
      Add(Line);
      AddOutput(Line, GetOEMCP);
      AddOutput(Line, CP_UTF8);
    end;
end;

function MaskSecrets(const AText: string): string;
var
  S: string;
begin
  Result := AText;
  for S in Hidden do
    Result := Result.Replace(S, SecretMask);
end;

function ContainsSecret(const AText: string): Boolean;
var
  S: string;
begin
  Result := False;
  for S in Hidden do
    if Pos(S, AText) > 0 then
      Exit(True);
end;

{ Environment of external programs }

procedure ClearProgramSecrets;
begin
  ProgramSecrets := nil;
end;

procedure AddProgramSecret(const AName, AValue: string);
var
  Secret: TPair<string, string>;
begin
  for Secret in ProgramSecrets do
    if SameText(Secret.Key, AName) then
      Exit;
  ProgramSecrets := ProgramSecrets +
    [TPair<string, string>.Create(AName, AValue)];
end;

procedure RunWithProgramSecrets(const ARun: TProc);
var
  Secrets, Old: TArray<TPair<string, string>>;
  Secret: TPair<string, string>;
begin
  Secrets := ProgramSecrets;
  ProgramSecrets := nil;
  Old := nil;
  try
    for Secret in Secrets do
    begin
      Old := Old + [TPair<string, string>.Create(Secret.Key,
        System.SysUtils.GetEnvironmentVariable(Secret.Key))];
      Win32Check(SetEnvironmentVariable(PChar(Secret.Key),
        PChar(Secret.Value)));
    end;
    ARun();
  finally
    for Secret in Old do
      if Secret.Value = '' then
        SetEnvironmentVariable(PChar(Secret.Key), nil)
      else
        SetEnvironmentVariable(PChar(Secret.Key), PChar(Secret.Value));
  end;
end;

end.
