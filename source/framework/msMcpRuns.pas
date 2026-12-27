(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Runs of the MCP server: starts the processes, reads their state and stops them
-----------------------------------------------------------------------------*)

unit msMcpRuns;

interface

uses
  System.SysUtils, System.JSON, System.SyncObjs, Winapi.Windows;

type
  TMcpRun = class
  private
    FNumber: Integer;
    FScript: string;
    FFolder: string;
    FProcess: TProcessInformation;
    FJob: THandle;
    FStop: THandle;
    FLock: TCriticalSection;
    FIsKilled: Boolean;
    FIsEnded: Boolean;
    procedure Start(const ADir: string);
    procedure CheckEnd;
    function GetLog(AFrom: Integer; out ACount, AFirst: Integer): string;
  public
    constructor Create(ANumber: Integer; const AScript, ADir: string;
      AInputs: TJSONObject);
    destructor Destroy; override;
    function IsRunning: Boolean;
    // Until the run has ended, the time is over or ACancel is set
    procedure Wait(AMilliseconds: Cardinal; ACancel: TEvent);
    // The script is asked to stop. It is ended after some seconds, or at once
    // when AEnding is set.
    procedure Stop(AEnding: TEvent);
    // ALogFrom = 0: the last lines of the log
    function Describe(ALogFrom: Integer): TJSONObject;
    property Number: Integer read FNumber;
  end;

implementation

uses
  System.Classes, System.IOUtils, System.DateUtils, System.StrUtils, msMcpRun, msAtoms;

const
  KeepDays = 14;
  StopTimeout = 8000;
  LastLogLines = 40;
  MaxLogLines = 400;
  MaxLogSize = 20000;

resourcestring
  stdRunKilled = 'The script did not react and was ended';
  stdRunCrashed = 'The run ended without a result (exit code %d)';

function RunsFolder: string;
begin
  Result := IncludeTrailingPathDelimiter(System.SysUtils.GetEnvironmentVariable
    ('LOCALAPPDATA')) + 'MakeStudio\runs\';
end;

procedure DeleteOldRuns;
var
  Folder: string;
begin
  if TDirectory.Exists(RunsFolder) then
    for Folder in TDirectory.GetDirectories(RunsFolder, 'run-*') do
      if DaysBetween(Now, TDirectory.GetCreationTime(Folder)) > KeepDays then
        try
          TDirectory.Delete(Folder, True);
        except
          on E: Exception do; // still open in an editor, next time
        end;
end;

{ TMcpRun }

constructor TMcpRun.Create(ANumber: Integer; const AScript, ADir: string;
  AInputs: TJSONObject);
var
  Request: TJSONObject;
  Id: string;
begin
  inherited Create;
  FNumber := ANumber;
  FScript := AScript;
  FLock := TCriticalSection.Create;
  DeleteOldRuns;
  Id := TGUID.NewGuid.ToString.Trim(['{', '}']);
  FFolder := RunsFolder + 'run-' + FormatDateTime('yyyymmdd-hhnnss-', Now) +
    Id.Substring(0, 8) + '\';
  ForceDirectories(FFolder);
  FStop := CreateEvent(nil, True, False, PChar('Local\MakeStudioRun-' + Id));
  Win32Check(FStop <> 0);
  Request := TJSONObject.Create;
  try
    Request.AddPair('path', AScript);
    Request.AddPair('stop', 'Local\MakeStudioRun-' + Id);
    Request.AddPair('inputs', AInputs.Clone as TJSONObject);
    TFile.WriteAllBytes(FFolder + RunRequestFile,
      TEncoding.UTF8.GetBytes(Request.ToJSON));
  finally
    Request.Free;
  end;
  Start(ADir);
end;

destructor TMcpRun.Destroy;
begin
  // ends the script if it still runs
  if FJob <> 0 then
  begin
    if (FProcess.hProcess <> 0) and IsRunning then
    begin
      TerminateJobObject(FJob, 1);
      WaitForSingleObject(FProcess.hProcess, 2000);
      IsRunning; // removes what is left
    end;
    CloseHandle(FJob);
  end;
  if FProcess.hProcess <> 0 then
  begin
    CloseHandle(FProcess.hThread);
    CloseHandle(FProcess.hProcess);
  end;
  if FStop <> 0 then
    CloseHandle(FStop);
  FLock.Free;
  inherited;
end;

procedure TMcpRun.Start(const ADir: string);
var
  Security: TSecurityAttributes;
  Startup: TStartupInfo;
  Limits: TJobObjectExtendedLimitInformation;
  CommandLine: string;
  Null: THandle;
begin
  Security := Default (TSecurityAttributes);
  Security.nLength := SizeOf(Security);
  Security.bInheritHandle := True;
  Null := CreateFile('NUL', GENERIC_READ or GENERIC_WRITE, FILE_SHARE_READ or
    FILE_SHARE_WRITE, @Security, OPEN_EXISTING, 0, 0);
  try
    FJob := CreateJobObject(PSecurityAttributes(nil), nil);
    Limits := Default (TJobObjectExtendedLimitInformation);
    Limits.BasicLimitInformation.LimitFlags :=
      JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE;
    SetInformationJobObject(FJob, JobObjectExtendedLimitInformation, @Limits,
      SizeOf(Limits));
    Startup := Default (TStartupInfo);
    Startup.cb := SizeOf(Startup);
    Startup.dwFlags := STARTF_USESTDHANDLES;
    Startup.hStdInput := Null;
    Startup.hStdOutput := Null;
    Startup.hStdError := Null;
    CommandLine := Format('"%s" /mcp-run "%s"', [ParamStr(0),
      ExcludeTrailingPathDelimiter(FFolder)]);
    UniqueString(CommandLine);
    Win32Check(CreateProcess(PChar(ParamStr(0)), PChar(CommandLine), nil, nil,
      True, CREATE_NO_WINDOW or CREATE_SUSPENDED, nil, PChar(ADir), Startup,
      FProcess));
    AssignProcessToJobObject(FJob, FProcess.hProcess);
    // the window of the approval may come to the front
    AllowSetForegroundWindow(FProcess.dwProcessId);
    ResumeThread(FProcess.hThread);
  finally
    CloseHandle(Null);
  end;
end;

function TMcpRun.IsRunning: Boolean;
begin
  Result := WaitForSingleObject(FProcess.hProcess, 0) = WAIT_TIMEOUT;
  if not Result then
    CheckEnd;
end;

procedure TMcpRun.CheckEnd;
var
  Limits: TJobObjectExtendedLimitInformation;
begin
  FLock.Enter;
  try
    if FIsEnded then
      Exit;
    FIsEnded := True;
    DeleteAtoms(FProcess.dwProcessId, FProcess.dwThreadId);
    // programs which were left in the background, on purpose, go on
    Limits := Default (TJobObjectExtendedLimitInformation);
    SetInformationJobObject(FJob, JobObjectExtendedLimitInformation, @Limits,
      SizeOf(Limits));
  finally
    FLock.Leave;
  end;
end;

procedure TMcpRun.Wait(AMilliseconds: Cardinal; ACancel: TEvent);
var
  Handles: array [0 .. 1] of THandle;
begin
  Handles[0] := FProcess.hProcess;
  Handles[1] := ACancel.Handle;
  WaitForMultipleObjects(2, @Handles, False, AMilliseconds);
end;

procedure TMcpRun.Stop(AEnding: TEvent);
begin
  if not IsRunning then
    Exit;
  SetEvent(FStop);
  Wait(StopTimeout, AEnding);
  if IsRunning then
  begin
    FIsKilled := True;
    TerminateJobObject(FJob, 1);
    WaitForSingleObject(FProcess.hProcess, 5000);
  end;
end;

function ReadShared(const AFilename: string): string;
var
  Stream: TFileStream;
  Bytes: TBytes;
begin
  Result := '';
  if not FileExists(AFilename) then
    Exit;
  Stream := TFileStream.Create(AFilename, fmOpenRead or fmShareDenyNone);
  try
    SetLength(Bytes, Stream.Size);
    SetLength(Bytes, Stream.Read(Bytes, Length(Bytes)));
  finally
    Stream.Free;
  end;
  // the last line can be incomplete, also in the middle of a character
  while (Bytes <> nil) and (Bytes[High(Bytes)] <> 10) do
    SetLength(Bytes, Length(Bytes) - 1);
  Result := TEncoding.UTF8.GetString(Bytes);
end;

function TMcpRun.GetLog(AFrom: Integer; out ACount, AFirst: Integer): string;
var
  Lines, Part: TStringList;
  I, Size: Integer;
begin
  Lines := TStringList.Create;
  Part := TStringList.Create;
  try
    Lines.Text := ReadShared(FFolder + RunLogFile);
    ACount := Lines.Count;
    AFirst := AFrom;
    if AFrom < 1 then
    begin
      AFirst := Lines.Count - LastLogLines + 1;
      if AFirst < 1 then
        AFirst := 1;
    end;
    Size := 0;
    for I := AFirst - 1 to Lines.Count - 1 do
    begin
      Inc(Size, Length(Lines[I]) + 1);
      // at least one line, otherwise the next part would be the same
      if (Part.Count = MaxLogLines) or (Size > MaxLogSize) and
        (Part.Count > 0) then
        Break;
      Part.Add(Lines[I].Substring(0, MaxLogSize));
    end;
    Result := string.Join(#10, Part.ToStringArray);
  finally
    Part.Free;
    Lines.Free;
  end;
end;

function TMcpRun.Describe(ALogFrom: Integer): TJSONObject;
var
  State, Log: string;
  Run: TJSONObject;
  Pair: TJSONPair;
  Error: TJSONObject;
  Count, First: Integer;
  ExitCode: DWORD;
begin
  Result := TJSONObject.Create;
  Result.AddPair('run', TJSONNumber.Create(FNumber));
  State := 'running';
  if not IsRunning then
    State := 'finished'
  else if FileExists(FFolder + RunWaitingFile) then
    State := 'waiting for the user';
  Result.AddPair('state', State);
  Result.AddPair('script', FScript);

  if State = 'finished' then
  begin
    Run := nil;
    if not FIsKilled and FileExists(FFolder + RunResultFile) then
      Run := TJSONObject.ParseJSONValue(TFile.ReadAllText(FFolder +
        RunResultFile, TEncoding.UTF8)) as TJSONObject;
    try
      if Run <> nil then
        for Pair in Run do
          Result.AddPair(Pair.Clone as TJSONPair)
      else
      begin
        GetExitCodeProcess(FProcess.hProcess, ExitCode);
        Result.AddPair('success', TJSONBool.Create(False));
        Error := TJSONObject.Create;
        Result.AddPair('error', Error);
        Error.AddPair('message', IfThen(FIsKilled, stdRunKilled,
          Format(stdRunCrashed, [ExitCode])));
      end;
    finally
      Run.Free;
    end;
  end;

  Log := GetLog(ALogFrom, Count, First);
  Result.AddPair('log', Log);
  Result.AddPair('log_first_line', TJSONNumber.Create(First));
  Result.AddPair('log_lines', TJSONNumber.Create(Count));
  Result.AddPair('log_file', FFolder + RunLogFile);
end;

end.
