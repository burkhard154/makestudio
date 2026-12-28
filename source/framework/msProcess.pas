(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Starts a program without a window and passes on its output line by line.
UTF-8 is recognized, other output is read in the DOS character set.
-----------------------------------------------------------------------------*)

unit msProcess;

interface

uses
  System.SysUtils, System.Generics.Collections, Winapi.Windows;

type
  // Environment variables of the new program. It starts with a copy of the
  // own ones. In contrast to SetEnvironmentVariable, the length of a value is
  // not limited to 32767 characters
  TProcessEnvironment = class
  private
    FVariables: TList<TPair<string, string>>;
    function IndexOf(const AName: string): Integer;
    function GetBlock: string;
  public
    constructor Create;
    destructor Destroy; override;
    procedure SetValue(const AName, AValue: string);
    procedure Remove(const AName: string);
  end;

  TOutputLine = reference to procedure(const ALine: string; AIsError: Boolean);

// Returns the exit code. If the user cancels the program, it is stopped
// together with all programs it has started
function RunProcess(const AFilename: string; const AArguments: TArray<string>;
  const ADir: string; AEnvironment: TProcessEnvironment;
  const AOnLine: TOutputLine): Integer;
// Starts a console program without a window, its input and output are empty.
// It waits for ResumeThread. If the returned job is closed, it is ended with all
// programs it has started. The handles must be closed.
function StartInJob(const AFilename, AArguments, ADir: string;
  out AProcess: TProcessInformation): THandle;
// Programs which still run are not ended when the job is closed
procedure ReleaseJob(AJob: THandle);
procedure SetProcessCanceled(ACanceled: Boolean);
function IsProcessCanceled: Boolean;

// Finds a program in ADir, then in the folders of PATH. A name with a folder is
// relative to ADir. Empty if it does not exist
function FindProgram(const AName, ADir: string): string;
// The place in ADir where FindProgram looks first
function GetProgramFilename(const AName, ADir: string): string;
// All programs with this name in the folders of PATH
function FindInPath(const AName: string): TArray<string>;
// For a 32-bit program, Windows would redirect the folder System32
function GetSystemFilename(const AFilename: string): string;

// UTF-8, or the given character set if the text is not valid
function DecodeText(const ABytes: TBytes; ACodePage: Cardinal): string;

resourcestring
  stdErrProcessStart = 'The program "%s" cannot be started: %s';
  stdErrProcessValue = 'The value of "%s" contains a null character';

implementation

uses
  System.Classes, System.Generics.Defaults, System.IOUtils, System.StrUtils,
  Vcl.Forms;

var
  ProcessCanceled: Boolean;

procedure SetProcessCanceled(ACanceled: Boolean);
begin
  ProcessCanceled := ACanceled;
end;

function IsProcessCanceled: Boolean;
begin
  Result := ProcessCanceled;
end;

{ Files }

function IsWow64: Boolean;
var
  Value: BOOL;
begin
  Result := IsWow64Process(GetCurrentProcess, Value) and Value;
end;

function GetSystemFilename(const AFilename: string): string;
var
  Root: string;
begin
  Result := AFilename;
  Root := IncludeTrailingPathDelimiter
    (System.SysUtils.GetEnvironmentVariable('SystemRoot'));
  if StartsText(Root + 'System32\', AFilename) and IsWow64 then
  begin
    Result := Root + 'Sysnative\' + Copy(AFilename, Length(Root) + 10);
    if not FileExists(Result) then
      Result := AFilename;
  end;
end;

function FindInPath(const AName: string): TArray<string>;
var
  Dir, Filename: string;
begin
  Result := nil;
  for Dir in System.SysUtils.GetEnvironmentVariable('PATH').Split([';']) do
    if Trim(Dir) <> '' then
    begin
      Filename := GetSystemFilename(IncludeTrailingPathDelimiter
        (Trim(Dir).DeQuotedString('"')) + AName);
      if FileExists(Filename) and (IndexText(Filename, Result) < 0) then
        Result := Result + [Filename];
    end;
end;

function AddProgramExt(const AName: string): string;
begin
  Result := AName;
  if not SameText(ExtractFileExt(Result), '.exe') and
    not SameText(ExtractFileExt(Result), '.com') then
    Result := Result + '.exe';
end;

function GetProgramFilename(const AName, ADir: string): string;
begin
  Result := AddProgramExt(AName);
  if not TPath.IsPathRooted(Result) then
    Result := IncludeTrailingPathDelimiter(ADir) + Result;
  Result := GetSystemFilename(ExpandFileName(Result));
end;

function FindProgram(const AName, ADir: string): string;
var
  Name: string;
  Found: TArray<string>;
begin
  Result := '';
  if AName = '' then
    Exit;
  Result := GetProgramFilename(AName, ADir);
  if FileExists(Result) then
    Exit;
  Result := '';
  Name := AddProgramExt(AName);
  if ExtractFilePath(Name) = '' then
  begin
    Found := FindInPath(Name);
    if Found <> nil then
      Result := Found[0];
  end;
end;

{ TProcessEnvironment }

constructor TProcessEnvironment.Create;
var
  Block, P: PChar;
  S: string;
  I: Integer;
begin
  inherited Create;
  FVariables := TList<TPair<string, string>>.Create;
  Block := GetEnvironmentStrings;
  try
    P := Block;
    while P^ <> #0 do
    begin
      S := P;
      // the current folders of the drives start with "=", for example "=C:"
      I := Pos('=', S, 2);
      if I > 0 then
        FVariables.Add(TPair<string, string>.Create(Copy(S, 1, I - 1),
          Copy(S, I + 1)));
      Inc(P, Length(S) + 1);
    end;
  finally
    FreeEnvironmentStrings(Block);
  end;
end;

destructor TProcessEnvironment.Destroy;
begin
  FVariables.Free;
  inherited;
end;

function TProcessEnvironment.IndexOf(const AName: string): Integer;
begin
  for Result := 0 to FVariables.Count - 1 do
    if SameText(FVariables[Result].Key, AName) then
      Exit;
  Result := -1;
end;

procedure TProcessEnvironment.Remove(const AName: string);
var
  I: Integer;
begin
  I := IndexOf(AName);
  if I >= 0 then
    FVariables.Delete(I);
end;

procedure TProcessEnvironment.SetValue(const AName, AValue: string);
begin
  if AValue.Contains(#0) then
    raise Exception.CreateFmt(stdErrProcessValue, [AName]);
  Remove(AName);
  FVariables.Add(TPair<string, string>.Create(AName, AValue));
end;

function TProcessEnvironment.GetBlock: string;
var
  Text: TStringBuilder;
  V: TPair<string, string>;
begin
  // Windows expects the names in alphabetical order
  FVariables.Sort(TComparer<TPair<string, string>>.Construct(
    function(const L, R: TPair<string, string>): Integer
    begin
      Result := CompareText(L.Key, R.Key);
    end));
  Text := TStringBuilder.Create;
  try
    for V in FVariables do
      Text.Append(V.Key).Append('=').Append(V.Value).Append(#0);
    Result := Text.Append(#0).ToString;
  finally
    Text.Free;
  end;
end;

{ Output }

function DecodeText(const ABytes: TBytes; ACodePage: Cardinal): string;

var
  Text: string;

  function Decode(ACode, AFlags: Cardinal): Boolean;
  var
    Count: Integer;
  begin
    Count := MultiByteToWideChar(ACode, AFlags, PAnsiChar(ABytes),
      Length(ABytes), nil, 0);
    SetLength(Text, Count);
    if Count > 0 then
      MultiByteToWideChar(ACode, AFlags, PAnsiChar(ABytes), Length(ABytes),
        PChar(Text), Count);
    Result := Count > 0;
  end;

begin
  Text := '';
  if (ABytes <> nil) and not Decode(CP_UTF8, MB_ERR_INVALID_CHARS) then
    Decode(ACodePage, 0);
  Result := Text;
end;

type
  TOutputReader = class
  private
    FRead, FWrite: THandle;
    FBuffer: TBytes; // start of a line which is not complete yet
    FIsError: Boolean;
    FOnLine: TOutputLine;
    procedure Line(const ABytes: TBytes);
  public
    constructor Create(AIsError: Boolean; const AOnLine: TOutputLine);
    destructor Destroy; override;
    procedure CloseWrite;
    function ReadAvailable: Boolean;
    procedure Finish;
  end;

constructor TOutputReader.Create(AIsError: Boolean;
  const AOnLine: TOutputLine);
var
  Security: TSecurityAttributes;
begin
  inherited Create;
  FIsError := AIsError;
  FOnLine := AOnLine;
  Security := Default (TSecurityAttributes);
  Security.nLength := SizeOf(Security);
  Security.bInheritHandle := True;
  Win32Check(CreatePipe(FRead, FWrite, @Security, 65536));
  Win32Check(SetHandleInformation(FRead, HANDLE_FLAG_INHERIT, 0));
end;

destructor TOutputReader.Destroy;
begin
  CloseWrite;
  if FRead <> 0 then
    CloseHandle(FRead);
  inherited;
end;

procedure TOutputReader.CloseWrite;
begin
  if FWrite <> 0 then
    CloseHandle(FWrite);
  FWrite := 0;
end;

procedure TOutputReader.Line(const ABytes: TBytes);
var
  S: string;
begin
  S := DecodeText(ABytes, GetOEMCP).TrimRight([#13]);
  if S.StartsWith(#$FEFF) then
    S := S.Substring(1);
  // a progress display overwrites its line, only the last text is visible
  FOnLine(S.Substring(S.LastIndexOf(#13) + 1).Replace(#0, ''), FIsError);
end;

function TOutputReader.ReadAvailable: Boolean;
var
  Available, Count: DWORD;
  Bytes: TBytes;
  I, Start: Integer;
begin
  // does not wait. After the end of the program, another one which still runs
  // in the background can keep the pipe open
  if not PeekNamedPipe(FRead, nil, 0, nil, @Available, nil) or (Available = 0)
  then
    Exit(False);
  SetLength(Bytes, Available);
  if not ReadFile(FRead, Bytes[0], Available, Count, nil) or (Count = 0) then
    Exit(False);
  SetLength(Bytes, Count);
  Start := 0;
  for I := 0 to High(Bytes) do
    if Bytes[I] = 10 then
    begin
      Line(FBuffer + Copy(Bytes, Start, I - Start));
      FBuffer := nil;
      Start := I + 1;
    end;
  FBuffer := FBuffer + Copy(Bytes, Start, Length(Bytes) - Start);
  Result := True;
end;

procedure TOutputReader.Finish;
begin
  // everything the program has written is already in the pipe. Not until it is
  // empty: a program in the background could write to it without a break
  ReadAvailable;
  if FBuffer <> nil then
    Line(FBuffer);
  FBuffer := nil;
end;

{ Start }

// The rules of the C runtime, which nearly all programs use
function QuoteArgument(const S: string): string;
var
  C: Char;
  Slashes: Integer;
begin
  if (S <> '') and (S.IndexOfAny([' ', #9, #10, #13, '"']) < 0) then
    Exit(S);
  Result := '"';
  Slashes := 0;
  for C in S do
  begin
    if C = '"' then
      Result := Result + StringOfChar('\', Slashes + 1);
    if C = '\' then
      Inc(Slashes)
    else
      Slashes := 0;
    Result := Result + C;
  end;
  Result := Result + StringOfChar('\', Slashes) + '"';
end;

function CreateJob(AProcess: THandle): THandle;
var
  Limits: TJobObjectExtendedLimitInformation;
begin
  Result := CreateJobObject(PSecurityAttributes(nil), nil);
  if Result = 0 then
    Exit;
  // the program also ends if Make Studio is closed
  Limits := Default (TJobObjectExtendedLimitInformation);
  Limits.BasicLimitInformation.LimitFlags := JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE;
  SetInformationJobObject(Result, JobObjectExtendedLimitInformation, @Limits,
    SizeOf(Limits));
  AssignProcessToJobObject(Result, AProcess);
end;

// Programs which were left in the background, on purpose, go on
procedure ReleaseJob(AJob: THandle);
var
  Limits: TJobObjectExtendedLimitInformation;
begin
  Limits := Default (TJobObjectExtendedLimitInformation);
  SetInformationJobObject(AJob, JobObjectExtendedLimitInformation, @Limits,
    SizeOf(Limits));
end;

function StartInJob(const AFilename, AArguments, ADir: string;
  out AProcess: TProcessInformation): THandle;
var
  Security: TSecurityAttributes;
  Startup: TStartupInfo;
  CommandLine: string;
  Null: THandle;
begin
  AProcess := Default (TProcessInformation);
  Security := Default (TSecurityAttributes);
  Security.nLength := SizeOf(Security);
  Security.bInheritHandle := True;
  Null := CreateFile('NUL', GENERIC_READ or GENERIC_WRITE, FILE_SHARE_READ or
    FILE_SHARE_WRITE, @Security, OPEN_EXISTING, 0, 0);
  try
    Startup := Default (TStartupInfo);
    Startup.cb := SizeOf(Startup);
    Startup.dwFlags := STARTF_USESTDHANDLES;
    Startup.hStdInput := Null;
    Startup.hStdOutput := Null;
    Startup.hStdError := Null;
    CommandLine := '"' + AFilename + '" ' + AArguments;
    UniqueString(CommandLine);
    if not CreateProcess(PChar(AFilename), PChar(CommandLine), nil, nil, True,
      CREATE_NO_WINDOW or CREATE_SUSPENDED, nil, PChar(ADir), Startup, AProcess)
    then
      raise Exception.CreateFmt(stdErrProcessStart, [AFilename,
        SysErrorMessage(GetLastError)]);
    Result := CreateJob(AProcess.hProcess);
  finally
    CloseHandle(Null);
  end;
end;

function RunProcess(const AFilename: string; const AArguments: TArray<string>;
  const ADir: string; AEnvironment: TProcessEnvironment;
  const AOnLine: TOutputLine): Integer;
var
  Output, Errors: TOutputReader;
  Input, Job: THandle;
  Security: TSecurityAttributes;
  Startup: TStartupInfo;
  Process: TProcessInformation;
  CommandLine, Block, Argument: string;
  ExitCode: DWORD;
  HasOutput, IsRunning: Boolean;
begin
  CommandLine := '"' + AFilename + '"';
  for Argument in AArguments do
    CommandLine := CommandLine + ' ' + QuoteArgument(Argument);
  UniqueString(CommandLine);
  Block := AEnvironment.GetBlock;

  Input := INVALID_HANDLE_VALUE;
  Errors := nil;
  Output := TOutputReader.Create(False, AOnLine);
  try
    Errors := TOutputReader.Create(True, AOnLine);
    // nobody could answer a question of the program
    Security := Default (TSecurityAttributes);
    Security.nLength := SizeOf(Security);
    Security.bInheritHandle := True;
    Input := CreateFile('NUL', GENERIC_READ, FILE_SHARE_READ or
      FILE_SHARE_WRITE, @Security, OPEN_EXISTING, 0, 0);

    Startup := Default (TStartupInfo);
    Startup.cb := SizeOf(Startup);
    Startup.dwFlags := STARTF_USESTDHANDLES;
    Startup.hStdInput := Input;
    Startup.hStdOutput := Output.FWrite;
    Startup.hStdError := Errors.FWrite;
    if not CreateProcess(PChar(AFilename), PChar(CommandLine), nil, nil, True,
      CREATE_NO_WINDOW or CREATE_SUSPENDED or CREATE_UNICODE_ENVIRONMENT,
      PChar(Block), PChar(ADir), Startup, Process) then
      raise Exception.CreateFmt(stdErrProcessStart, [AFilename,
        SysErrorMessage(GetLastError)]);
    Job := CreateJob(Process.hProcess);
    try
      ResumeThread(Process.hThread);
      Output.CloseWrite;
      Errors.CloseWrite;

      repeat
        IsRunning := WaitForSingleObject(Process.hProcess, 0) = WAIT_TIMEOUT;
        HasOutput := Output.ReadAvailable;
        HasOutput := Errors.ReadAvailable or HasOutput;
        Application.ProcessMessages;
        if IsRunning and not HasOutput and not ProcessCanceled then
          MsgWaitForMultipleObjects(1, Process.hProcess, False, 15,
            QS_ALLINPUT);
      until not IsRunning or ProcessCanceled;

      if ProcessCanceled then
      begin
        if (Job = 0) or not TerminateJobObject(Job, 1) then
          TerminateProcess(Process.hProcess, 1);
        WaitForSingleObject(Process.hProcess, 5000);
      end;
      Output.Finish;
      Errors.Finish;
      Win32Check(GetExitCodeProcess(Process.hProcess, ExitCode));
      Result := Integer(ExitCode);
      if (Job <> 0) and not ProcessCanceled then
        ReleaseJob(Job);
    finally
      CloseHandle(Process.hThread);
      CloseHandle(Process.hProcess);
      if Job <> 0 then
        CloseHandle(Job);
    end;
  finally
    if Input <> INVALID_HANDLE_VALUE then
      CloseHandle(Input);
    Errors.Free;
    Output.Free;
  end;
end;

end.
