(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Approval of scripts which are started by AI tools: all files a script consists
of, their checksums, and the list of scripts which are always allowed.
See doc/mcp-server.md.
-----------------------------------------------------------------------------*)

unit msApproval;

interface

uses
  System.SysUtils, System.Classes, Winapi.Windows;

type
  // A script and all scripts and code files it starts. The files are locked
  // against changes until this object is freed, so nothing can be exchanged
  // between the approval and the end of the run
  TScriptFiles = class
  private
    FFiles: TArray<string>;
    FHashes: TArray<string>;
    FHandles: TArray<THandle>;
    FPrograms: TArray<string>;
    FUnknown: TArray<string>;
    FSecrets: TArray<string>;
    FAiServices: TArray<string>;
    procedure Lock(const AFilename: string);
    procedure AddScript(const AFilename: string);
    procedure AddProgram(const AName, ADir: string);
    procedure AddSecret(const AName: string);
  public
    constructor Create(const AFilename: string);
    destructor Destroy; override;
    function Contains(const AFilename: string): Boolean;
    // Changes with every file, and if another program would be started
    function Checksum: string;
    property Files: TArray<string> read FFiles; // the script itself is first
    // are started, their content is not compared
    property Programs: TArray<string> read FPrograms;
    // "file (line): path", files which are not known before the start
    property Unknown: TArray<string> read FUnknown;
    property Secrets: TArray<string> read FSecrets; // names of the passwords
    // names of the services which get texts, empty: the default
    property AiServices: TArray<string> read FAiServices;
  end;

  TAllowedScript = record
    Filename: string;
    Checksum: string;
    Date: TDateTime;
    Tool: string; // offered to AI tools with this name, empty = not offered
  end;

// The object must exist as long as scripts run. nil: no limits
procedure SetApprovedFiles(AFiles: TScriptFiles);
// Raises an exception if a file is started which was not approved
procedure CheckApprovedFile(const AFilename: string);

function ListAllowedScripts: TArray<TAllowedScript>;
// Encrypts or decrypts data, only the same user can read them
function CryptForUser(const ABytes: TBytes; AProtect: Boolean): TBytes;
// Another value after every change of the list
function GetAllowedListTime: TDateTime;
function IsAlwaysAllowed(AFiles: TScriptFiles): Boolean;
procedure AllowAlways(AFiles: TScriptFiles);
procedure RemoveAllowedScript(const AFilename: string);
procedure CheckToolInputs(const AFilename: string);
// The name is made of the filename. AUsed: names of other tools. Raises an
// exception if the script cannot be a tool
procedure OfferAllowedScript(const AFilename: string; AIsOffered: Boolean;
  const AUsed: TArray<string>);

resourcestring
  stdErrNotApproved = 'The file "%s" was not part of the approval';
  stdErrLock = 'The file "%s" cannot be locked: %s';
  stdErrToolInput = 'The script cannot be a tool: AI tools only accept inputs ' +
    'with up to 64 letters without accents, digits, "_", "-" and ".", not "%s"';
  stdErrListBusy = 'The list of the allowed scripts is in use: %s';
  stdUnknownFile = '%s (%d): %s';

implementation

uses
  System.StrUtils, System.Hash, System.IOUtils, System.JSON, System.DateUtils,
  msScriptFormat, msExtensions, msDescribe, msInputs, msProcess, msUtils, msAiCommands;

var
  Approved: TScriptFiles;

{ TScriptFiles }

constructor TScriptFiles.Create(const AFilename: string);
begin
  inherited Create;
  AddScript(ExpandFileName(AFilename));
end;

destructor TScriptFiles.Destroy;
var
  Handle: THandle;
begin
  if Approved = Self then
    Approved := nil;
  for Handle in FHandles do
    CloseHandle(Handle);
  inherited;
end;

function TScriptFiles.Contains(const AFilename: string): Boolean;
begin
  Result := (IndexText(ExpandFileName(AFilename), FFiles) >= 0) or
    (IndexText(ExpandFileName(AFilename), FPrograms) >= 0);
end;

procedure TScriptFiles.Lock(const AFilename: string);
var
  Handle: THandle;
  Stream: THandleStream;
begin
  // others can read, but not write, delete or rename
  Handle := CreateFile(PChar(AFilename), GENERIC_READ, FILE_SHARE_READ, nil,
    OPEN_EXISTING, FILE_ATTRIBUTE_NORMAL, 0);
  if Handle = INVALID_HANDLE_VALUE then
    raise Exception.CreateFmt(stdErrLock, [AFilename,
      SysErrorMessage(GetLastError)]);
  FHandles := FHandles + [Handle];
  Stream := THandleStream.Create(Handle);
  try
    FHashes := FHashes + [THashSHA2.GetHashString(Stream)];
  finally
    Stream.Free;
  end;
  FFiles := FFiles + [AFilename];
end;

procedure TScriptFiles.AddSecret(const AName: string);
begin
  if (AName <> '') and (IndexText(AName, FSecrets) < 0) then
    FSecrets := FSecrets + [AName];
end;

// Only the path is compared. Otherwise a program which is put next to the
// script would be started instead of the one in PATH
procedure TScriptFiles.AddProgram(const AName, ADir: string);
var
  Filename: string;
begin
  Filename := FindProgram(AName, ADir);
  if (Filename = '') and (AName <> '') then
    // the script can create it, for example with a compiler
    Filename := GetProgramFilename(AName, ADir);
  if IndexText(Filename, FPrograms) < 0 then
    FPrograms := FPrograms + [Filename];
end;

procedure TScriptFiles.AddScript(const AFilename: string);
var
  Script: TScriptProgram;
  Command: TScriptCommand;
  Description: TCommandDescription;
  Item: TInputDescription;
  Param: TScriptParam;
  Path, Dir, Id, Venv: string;

  procedure AddUnknown(const AText: string);
  begin
    FUnknown := FUnknown + [Format(stdUnknownFile, [AFilename, Command.Line,
      AText])];
  end;

  procedure AddFile(AIsScript: Boolean);
  begin
    if Path.Contains('%') or not TPath.IsPathRooted(Path) or
      not FileExists(Path) then
      AddUnknown(Path)
    else if not Contains(Path) then
      if AIsScript then
        AddScript(ExpandFileName(Path))
      else
        Lock(ExpandFileName(Path));
  end;

begin
  Lock(AFilename);
  Dir := ExtractFileDir(AFilename);
  Script := TScriptProgram.Create;
  try
    LoadScriptFile(Script, AFilename);
    for Command in Script do
    begin
      if Command.Disabled then
        Continue;
      Id := Command.Identifier;
      if not Command.FindParam('Filename', Path) then
        Path := '';
      if MatchText(Id, ['block.include', 'command.run']) then
        AddFile(True)
      else if MatchText(Id, ['command.pythonfile', 'command.powershellfile'])
      then
        AddFile(False)
      else if SameText(Id, 'jvcsutils.batchmodule') then
      begin
        if not Command.FindParam('BatchFile', Path) then
          Path := '';
        AddFile(False);
      end
      else if SameText(Id, 'delphi32.module') and
        Command.FindParam('Action', Venv) and (Venv = '9') then
        AddFile(False) // run-batch
      else if IsAiCommand(Id) then
      begin
        if not Command.FindParam('Service', Path) then
          Path := '';
        if IndexText(Path, FAiServices) < 0 then
          FAiServices := FAiServices + [Path];
      end
      else if SameText(Id, 'command.program') then
      begin
        if Path.Contains('%') then
          AddUnknown(Path)
        else
          AddProgram(Path, Dir);
      end
      else if IsExtensionCommand(Id) then
      begin
        for Param in Command.Params do
          if StartsText(PasswordPrefix, Param.Name) then
            AddSecret(Param.Value);
        Description := FindExtensionCommand(Script.Used, Id);
        if Description is TExtensionDescription then
        begin
          Path := TExtensionDescription(Description).Filename;
          AddFile(True);
        end
        else
          AddUnknown(Id);
      end;
      if MatchText(Id, ['command.python', 'command.pythonfile']) then
      begin
        Venv := IncludeTrailingPathDelimiter(Dir) +
          '.venv\Scripts\python.exe';
        if FileExists(Venv) then
          AddProgram(Venv, Dir);
      end;
    end;
  finally
    Script.Free;
  end;
  for Item in ReadInputs(AFilename) do
    if Item.IsSecret then
      AddSecret(Item.StoredName);
end;

function TScriptFiles.Checksum: string;
var
  I: Integer;
  S: string;
begin
  S := '';
  for I := 0 to High(FFiles) do
    S := S + AnsiLowerCase(FFiles[I]) + #10 + FHashes[I] + #10;
  for I := 0 to High(FPrograms) do
    S := S + 'program ' + AnsiLowerCase(FPrograms[I]) + #10;
  Result := THashSHA2.GetHashString(S);
end;

{ Files of the current run }

procedure SetApprovedFiles(AFiles: TScriptFiles);
begin
  Approved := AFiles;
end;

procedure CheckApprovedFile(const AFilename: string);
begin
  // with unknown files the user has allowed them for this run
  if (Approved <> nil) and (Approved.Unknown = nil) and
    not Approved.Contains(AFilename) then
    raise Exception.CreateFmt(stdErrNotApproved, [AFilename]);
end;

{ List. It is encrypted for the user: an AI tool which can only write files
  cannot add a script }

type
  TDataBlob = record
    Size: DWORD;
    Data: PByte;
  end;

function CryptProtectData(const AIn: TDataBlob; ADescription: PWideChar;
  AEntropy, AReserved, APrompt: Pointer; AFlags: DWORD;
  out AOut: TDataBlob): BOOL; stdcall; external 'crypt32.dll';
function CryptUnprotectData(const AIn: TDataBlob; ADescription: Pointer;
  AEntropy, AReserved, APrompt: Pointer; AFlags: DWORD;
  out AOut: TDataBlob): BOOL; stdcall; external 'crypt32.dll';

const
  CRYPTPROTECT_UI_FORBIDDEN = 1;

function ListFilename: string;
begin
  // the tests use another folder
  Result := IncludeTrailingPathDelimiter(System.SysUtils.
    GetEnvironmentVariable('APPDATA')) + 'MakeStudio\ai-access.dat';
end;

function CryptForUser(const ABytes: TBytes; AProtect: Boolean): TBytes;
var
  Source, Target: TDataBlob;
  Ok: Boolean;
begin
  Source.Size := Length(ABytes);
  Source.Data := PByte(ABytes);
  if AProtect then
    Ok := CryptProtectData(Source, 'Make Studio', nil, nil, nil,
      CRYPTPROTECT_UI_FORBIDDEN, Target)
  else
    Ok := CryptUnprotectData(Source, nil, nil, nil, nil,
      CRYPTPROTECT_UI_FORBIDDEN, Target);
  Win32Check(Ok);
  SetLength(Result, Target.Size);
  if Target.Size > 0 then
    Move(Target.Data^, Result[0], Target.Size);
  LocalFree(HLOCAL(Target.Data));
end;

function ListAllowedScripts: TArray<TAllowedScript>;
var
  List: TJSONValue;
  Item: TJSONValue;
  A: TAllowedScript;
begin
  Result := nil;
  if not FileExists(ListFilename) then
    Exit;
  List := nil;
  try
    try
      List := TJSONObject.ParseJSONValue(TEncoding.UTF8.GetString
        (CryptForUser(TFile.ReadAllBytes(ListFilename), False)));
      if List is TJSONArray then
        for Item in TJSONArray(List) do
        begin
          A.Filename := Item.GetValue<string>('file');
          A.Checksum := Item.GetValue<string>('checksum');
          A.Date := ISO8601ToDate(Item.GetValue<string>('date'), False);
          A.Tool := '';
          Item.TryGetValue<string>('tool', A.Tool);
          Result := Result + [A];
        end;
    except
      // a damaged list, or one of another user: nothing is allowed
      on E: Exception do
        Result := nil;
    end;
  finally
    List.Free;
  end;
end;

procedure SaveList(const AList: TArray<TAllowedScript>);
var
  List: TJSONArray;
  Item: TJSONObject;
  A: TAllowedScript;
  Temp: string;
begin
  List := TJSONArray.Create;
  try
    for A in AList do
    begin
      Item := TJSONObject.Create;
      List.AddElement(Item);
      Item.AddPair('file', A.Filename);
      Item.AddPair('checksum', A.Checksum);
      Item.AddPair('date', DateToISO8601(A.Date, False));
      if A.Tool <> '' then
        Item.AddPair('tool', A.Tool);
    end;
    ForceDirectories(ExtractFileDir(ListFilename));
    Temp := ListFilename + '.' + IntToStr(GetCurrentProcessId);
    TFile.WriteAllBytes(Temp, CryptForUser(TEncoding.UTF8.GetBytes
      (List.ToJSON), True));
    if not MoveFileEx(PChar(Temp), PChar(ListFilename),
      MOVEFILE_REPLACE_EXISTING) then
    begin
      System.SysUtils.DeleteFile(Temp);
      RaiseLastOSError;
    end;
  finally
    List.Free;
  end;
end;

function GetAllowedListTime: TDateTime;
begin
  if not FileAge(ListFilename, Result) then
    Result := 0;
end;

function IsAlwaysAllowed(AFiles: TScriptFiles): Boolean;
var
  A: TAllowedScript;
begin
  Result := False;
  if AFiles.Unknown = nil then
    for A in ListAllowedScripts do
      Result := Result or SameText(A.Filename, AFiles.Files[0]) and
        (A.Checksum = AFiles.Checksum);
end;

function Without(const AFilename: string): TArray<TAllowedScript>;
var
  A: TAllowedScript;
begin
  Result := nil;
  for A in ListAllowedScripts do
    if not SameText(A.Filename, AFilename) then
      Result := Result + [A];
end;

// Reading, changing and writing the list is one step for all processes.
// Otherwise a script which the user has just removed could come back.
function LockList: THandle;
const
  Timeout = 10000;
var
  Start: UInt64;
begin
  ForceDirectories(ExtractFileDir(ListFilename));
  Start := GetTickCount64;
  repeat
    Result := CreateFile(PChar(ListFilename + '.lock'), GENERIC_READ or
      GENERIC_WRITE, 0, nil, OPEN_ALWAYS, FILE_ATTRIBUTE_NORMAL, 0);
    if Result <> INVALID_HANDLE_VALUE then
      Exit;
    if (GetLastError <> ERROR_SHARING_VIOLATION) or
      (GetTickCount64 - Start > Timeout) then
      raise Exception.CreateFmt(stdErrListBusy,
        [SysErrorMessage(GetLastError)]);
    Sleep(50);
  until False;
end;

procedure AllowAlways(AFiles: TScriptFiles);
var
  A, Old: TAllowedScript;
  Lock: THandle;
begin
  if AFiles.Unknown <> nil then
    Exit;
  A.Filename := AFiles.Files[0];
  A.Checksum := AFiles.Checksum;
  A.Date := Now;
  A.Tool := '';
  Lock := LockList;
  try
    // a changed script is the same tool again
    for Old in ListAllowedScripts do
      if SameText(Old.Filename, A.Filename) then
        A.Tool := Old.Tool;
    SaveList(Without(A.Filename) + [A]);
  finally
    CloseHandle(Lock);
  end;
end;

procedure RemoveAllowedScript(const AFilename: string);
var
  Lock: THandle;
begin
  Lock := LockList;
  try
    SaveList(Without(AFilename));
  finally
    CloseHandle(Lock);
  end;
end;

// Lower case letters, digits and "_", as AI tools expect it
function GetToolName(const AFilename: string; const AUsed: TArray<string>)
  : string;
const
  MaxLength = 40; // AI tools add the name of the server
var
  C: Char;
  Name: string;
  I: Integer;
begin
  Name := '';
  for C in TPath.GetFileNameWithoutExtension(AFilename).ToLower do
    case C of
      'a' .. 'z', '0' .. '9':
        Name := Name + C;
      #$E4:
        Name := Name + 'ae';
      #$F6:
        Name := Name + 'oe';
      #$FC:
        Name := Name + 'ue';
      #$DF:
        Name := Name + 'ss';
    else
      if (Name <> '') and not Name.EndsWith('_') then
        Name := Name + '_';
    end;
  Name := Name.Substring(0, MaxLength).TrimRight(['_']);
  if Name = '' then
    Name := 'script';
  Result := Name;
  I := 1;
  while MatchStr(Result, AUsed) do
  begin
    Inc(I);
    Result := Name + '_' + IntToStr(I);
  end;
end;

procedure CheckToolInputs(const AFilename: string);
var
  D: TInputDescription;
  C: Char;
  IsOk: Boolean;
begin
  for D in ReadInputs(AFilename) do
    if D.IsInput then
    begin
      IsOk := Length(D.Name) <= 64;
      for C in D.Name do
        IsOk := IsOk and (Ord(C) < $80);
      if not IsOk then
        raise Exception.CreateFmt(stdErrToolInput, [D.Name]);
    end;
end;

procedure OfferAllowedScript(const AFilename: string; AIsOffered: Boolean;
  const AUsed: TArray<string>);
var
  List: TArray<TAllowedScript>;
  Used: TArray<string>;
  Lock: THandle;
  I: Integer;
begin
  if AIsOffered then
    CheckToolInputs(AFilename);
  Lock := LockList;
  try
    List := ListAllowedScripts;
    Used := AUsed;
    for I := 0 to High(List) do
      if not SameText(List[I].Filename, AFilename) then
        Used := Used + [List[I].Tool];
    for I := 0 to High(List) do
      if SameText(List[I].Filename, AFilename) then
        if not AIsOffered then
          List[I].Tool := ''
        else if List[I].Tool = '' then
          List[I].Tool := GetToolName(AFilename, Used);
    SaveList(List);
  finally
    CloseHandle(Lock);
  end;
end;

end.
