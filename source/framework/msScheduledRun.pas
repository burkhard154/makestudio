(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Start of a script by the Task Scheduler: makestudio.exe has no console window
and starts ms.exe without one. Every run has its own folder: run.json is the
state, log.txt grows, result.json is written at the end. See doc/schedule.md.
-----------------------------------------------------------------------------*)

unit msScheduledRun;

interface

const
  ScheduledParam = '/scheduled';
  TimeLimitParam = '/time-limit';
  ApprovedParam = '/approved';
  DefaultTimeLimit = 12 * 60; // minutes

type
  TScheduledRun = record
    Folder: string; // empty: no run yet
    Started: TDateTime;
    IsFinished: Boolean;
    IsOk: Boolean;
    Message: string;
    function LogFile: string;
  end;

// Name of the task and of the folders, the same for the same script and user
function GetScheduleKey(const AScript: string): string;
function GetLastRun(const AScript: string): TScheduledRun;

function IsScheduledStart: Boolean;
// Returns the exit code
function RunScheduled: Integer;

implementation

uses
  System.SysUtils, System.Classes, System.JSON, System.IOUtils, System.DateUtils,
  System.Hash, System.Generics.Collections, Winapi.Windows, msProcess, msAtoms;

const
  KeepDays = 14;
  KeepRuns = 200;
  StateFile = 'run.json';
  LogName = 'log.txt';
  ResultFile = 'result.json';

resourcestring
  stdScheduledTimeout = 'The script was ended after the time limit of %d ' +
    'minutes';
  stdScheduledCrashed = 'The run ended without a result (exit code %d)';

function RunsFolder: string;
begin
  Result := IncludeTrailingPathDelimiter(System.SysUtils.GetEnvironmentVariable
    ('LOCALAPPDATA')) + 'MakeStudio\runs\';
end;

function GetScheduleKey(const AScript: string): string;
var
  C: Char;
begin
  Result := '';
  // also without the characters of a search pattern
  for C in ChangeFileExt(ExtractFileName(AScript), '') do
    if CharInSet(C, ['"', '/', '\', ':', '*', '?', '<', '>', '|']) then
      Result := Result + '_'
    else
      Result := Result + C;
  Result := Result.Substring(0, 60) + ' ' +
    THashSHA2.GetHashString(AnsiLowerCase(ExpandFileName(AScript) + '|' +
    System.SysUtils.GetEnvironmentVariable('USERDOMAIN') + '\' +
    System.SysUtils.GetEnvironmentVariable('USERNAME'))).Substring(0, 8);
end;

// The newest is the last one
function ListRuns(const AKey: string): TArray<string>;
begin
  Result := nil;
  if not TDirectory.Exists(RunsFolder) then
    Exit;
  Result := TDirectory.GetDirectories(RunsFolder, 'schedule ' + AKey + ' *');
  TArray.Sort<string>(Result);
end;

function ReadRun(const AFolder: string): TScheduledRun;
var
  Json: TJSONValue;
  S: string;
begin
  Result := Default (TScheduledRun);
  Result.Folder := IncludeTrailingPathDelimiter(AFolder);
  Json := nil;
  try
    try
      Json := TJSONObject.ParseJSONValue(TFile.ReadAllText(Result.Folder +
        StateFile, TEncoding.UTF8));
      if Json = nil then
        Exit;
      if Json.TryGetValue<string>('started', S) then
        Result.Started := ISO8601ToDate(S, False);
      Result.IsFinished := Json.TryGetValue<Boolean>('success', Result.IsOk);
      Json.TryGetValue<string>('message', Result.Message);
    except
      on E: Exception do; // missing or damaged: a run which has not finished
    end;
  finally
    Json.Free;
  end;
end;

function GetLastRun(const AScript: string): TScheduledRun;
var
  Folders: TArray<string>;
begin
  Folders := ListRuns(GetScheduleKey(AScript));
  if Folders = nil then
    Result := Default (TScheduledRun)
  else
    Result := ReadRun(Folders[High(Folders)]);
end;

{ TScheduledRun }

function TScheduledRun.LogFile: string;
begin
  Result := Folder + LogName;
end;

// The last run and the last one with an error are always kept
procedure DeleteOldRuns(const AKey: string);
var
  Folders: TArray<string>;
  I: Integer;
  Run: TScheduledRun;
  HasFailed, IsLastFailed: Boolean;
begin
  Folders := ListRuns(AKey);
  HasFailed := False;
  for I := High(Folders) downto 0 do
  begin
    IsLastFailed := False;
    if not HasFailed then
    begin
      Run := ReadRun(Folders[I]);
      IsLastFailed := not(Run.IsFinished and Run.IsOk);
      HasFailed := IsLastFailed;
    end;
    if IsLastFailed or (I = High(Folders)) or (I > High(Folders) - KeepRuns) and
      (DaysBetween(Now, TDirectory.GetCreationTime(Folders[I])) <= KeepDays)
    then
      Continue;
    try
      TDirectory.Delete(Folders[I], True);
    except
      on E: Exception do; // still open in an editor, next time
    end;
  end;
end;

function IsScheduledStart: Boolean;
begin
  Result := SameText(ParamStr(1), ScheduledParam) and (ParamCount > 1);
end;

procedure SaveState(const AFolder: string; AState: TJSONObject);
begin
  TFile.WriteAllBytes(AFolder + StateFile + '.new',
    TEncoding.UTF8.GetBytes(AState.Format(2)));
  // nobody sees half of a file
  Win32Check(MoveFileEx(PChar(AFolder + StateFile + '.new'), PChar(AFolder +
    StateFile), MOVEFILE_REPLACE_EXISTING));
end;

procedure Finish(const AFolder: string; AState: TJSONObject;
  const AError: string; AExitCode: Cardinal);
var
  Json: TJSONValue;
  IsOk: Boolean;
  Text: string;
begin
  IsOk := False;
  Text := AError;
  Json := nil;
  try
    if FileExists(AFolder + ResultFile) then
      Json := TJSONObject.ParseJSONValue(TFile.ReadAllText(AFolder +
        ResultFile, TEncoding.UTF8));
    if (Json <> nil) and Json.TryGetValue<Boolean>('success', IsOk) then
    begin
      Text := '';
      if not IsOk then
        Json.TryGetValue<string>('error.message', Text);
    end
    else if Text = '' then
      Text := Format(stdScheduledCrashed, [AExitCode]);
  finally
    Json.Free;
  end;
  AState.AddPair('ended', DateToISO8601(Now, False));
  AState.AddPair('success', TJSONBool.Create(IsOk));
  if Text <> '' then
    AState.AddPair('message', Text);
  SaveState(AFolder, AState);
end;

// ParamStr of Delphi reads a backslash in front of a quote as a normal
// character. The values cannot contain quotes
function Quote(const S: string): string;
begin
  Result := ' "' + S + '"';
end;

function RunScheduled: Integer;
var
  Script, Key, Folder, Arguments, Error, S: string;
  I, TimeLimit: Integer;
  State: TJSONObject;
  Process: TProcessInformation;
  Job: THandle;
  ExitCode: DWORD;
begin
  Script := ExpandFileName(ParamStr(2));
  TimeLimit := DefaultTimeLimit;
  Arguments := '';
  I := 3;
  while I <= ParamCount do
  begin
    S := ParamStr(I);
    if SameText(S, TimeLimitParam) then
    begin
      Inc(I);
      TimeLimit := StrToIntDef(ParamStr(I), DefaultTimeLimit);
    end
    else
      Arguments := Arguments + Quote(S);
    Inc(I);
  end;

  Key := GetScheduleKey(Script);
  Folder := RunsFolder + 'schedule ' + Key + ' ' +
    FormatDateTime('yyyymmdd-hhnnss-zzz', Now) + '\';
  ForceDirectories(Folder);
  State := TJSONObject.Create;
  try
    State.AddPair('script', Script);
    State.AddPair('started', DateToISO8601(Now, False));
    SaveState(Folder, State);
    Error := '';
    ExitCode := 1;
    try
      S := ExtractFilePath(ParamStr(0)) + 'ms.exe';
      Job := StartInJob(S, Quote(Script) + ' /unattended /log' +
        Quote(Folder + LogName) + ' /result' + Quote(Folder + ResultFile) +
        Arguments, ExtractFileDir(Script), Process);
      try
        ResumeThread(Process.hThread);
        if WaitForSingleObject(Process.hProcess, Cardinal(TimeLimit) * 60000) =
          WAIT_TIMEOUT then
        begin
          Error := Format(stdScheduledTimeout, [TimeLimit]);
          TerminateJobObject(Job, 1);
          WaitForSingleObject(Process.hProcess, 5000);
        end;
        GetExitCodeProcess(Process.hProcess, ExitCode);
        DeleteAtoms(Process.dwProcessId, Process.dwThreadId);
        // programs which were left in the background, on purpose, go on
        ReleaseJob(Job);
      finally
        CloseHandle(Process.hThread);
        CloseHandle(Process.hProcess);
        CloseHandle(Job);
      end;
    except
      on E: Exception do
        Error := E.Message;
    end;
    Finish(Folder, State, Error, ExitCode);
  finally
    State.Free;
  end;
  DeleteOldRuns(Key);
  Result := Integer(ExitCode);
end;

end.
