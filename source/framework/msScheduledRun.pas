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

uses
  System.JSON, msScheduleMessage;

const
  ScheduledParam = '/scheduled';
  TimeLimitParam = '/time-limit';
  ApprovedParam = '/approved';
  // the script for the message after an error, if it is not the common one
  ErrorScriptParam = '/on-error';
  ErrorApprovedParam = '/on-error-approved';
  RepeatParam = '/repeat'; // minutes
  DefaultTimeLimit = 12 * 60; // minutes

type
  TScheduledRun = record
    Folder: string; // empty: no run yet
    Started: TDateTime;
    IsFinished: Boolean;
    IsOk: Boolean;
    Message: string;
    Report: TMessageResult;
    function LogFile: string;
  end;

// Name of the task and of the folders, the same for the same script and user
function GetScheduleKey(const AScript: string): string;
function GetLastRun(const AScript: string): TScheduledRun;

function IsScheduledStart: Boolean;
// Returns the exit code
function RunScheduled: Integer;

function RunsFolder: string;
// Nobody sees half of a file
procedure SaveJson(const AFilename: string; AJson: TJSONObject);
// Runs a script without a window. AArguments start with a space
function RunScript(const AScript, AArguments, ALog, AResultFile: string;
  ATimeLimit: Integer): TScriptResult;

implementation

uses
  System.SysUtils, System.Classes, System.IOUtils, System.DateUtils,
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
      if Json.TryGetValue<string>('report.state', Result.Report.State) then
      begin
        Json.TryGetValue<Boolean>('report.success', Result.Report.IsOk);
        Json.TryGetValue<string>('report.message', Result.Report.Error);
      end;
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

procedure SaveJson(const AFilename: string; AJson: TJSONObject);
begin
  TFile.WriteAllBytes(AFilename + '.new',
    TEncoding.UTF8.GetBytes(AJson.Format(2)));
  Win32Check(MoveFileEx(PChar(AFilename + '.new'), PChar(AFilename),
    MOVEFILE_REPLACE_EXISTING));
end;

// ParamStr of Delphi reads a backslash in front of a quote as a normal
// character. The values cannot contain quotes
function Quote(const S: string): string;
begin
  Result := ' "' + S + '"';
end;

function RunScript(const AScript, AArguments, ALog, AResultFile: string;
  ATimeLimit: Integer): TScriptResult;
var
  Process: TProcessInformation;
  Job: THandle;
  Error: string;
  Json: TJSONValue;
begin
  Result := Default (TScriptResult);
  Result.ExitCode := 1;
  Error := '';
  Json := nil;
  try
    try
      Job := StartInJob(ExtractFilePath(ParamStr(0)) + 'ms.exe', Quote(AScript)
        + ' /unattended /log' + Quote(ALog) + ' /result' + Quote(AResultFile) +
        AArguments, ExtractFileDir(AScript), Process);
      try
        ResumeThread(Process.hThread);
        if WaitForSingleObject(Process.hProcess, Cardinal(ATimeLimit) * 60000) =
          WAIT_TIMEOUT then
        begin
          Error := Format(stdScheduledTimeout, [ATimeLimit]);
          TerminateJobObject(Job, 1);
          WaitForSingleObject(Process.hProcess, 5000);
        end;
        GetExitCodeProcess(Process.hProcess, Result.ExitCode);
        DeleteAtoms(Process.dwProcessId, Process.dwThreadId);
        // programs which were left in the background, on purpose, go on
        ReleaseJob(Job);
      finally
        CloseHandle(Process.hThread);
        CloseHandle(Process.hProcess);
        CloseHandle(Job);
      end;
      if FileExists(AResultFile) then
        Json := TJSONObject.ParseJSONValue(TFile.ReadAllText(AResultFile,
          TEncoding.UTF8));
    except
      on E: Exception do
        Error := E.Message;
    end;

    if (Json <> nil) and Json.TryGetValue<Boolean>('success', Result.IsOk) then
    begin
      if not Result.IsOk then
      begin
        Json.TryGetValue<string>('error.message', Result.Message);
        Json.TryGetValue<string>('error.command', Result.Command);
        Json.TryGetValue<Integer>('error.line', Result.Line);
      end;
    end
    else if Error <> '' then
      Result.Message := Error
    else
      Result.Message := Format(stdScheduledCrashed, [Result.ExitCode]);
  finally
    Json.Free;
  end;
end;

function RunScheduled: Integer;
var
  Script, Key, Folder, Arguments, S: string;
  I, TimeLimit: Integer;
  State, Item: TJSONObject;
  Started: TDateTime;
  Run: TScriptResult;
  ErrorScript: TErrorScript;
  Report: TMessageResult;

  // the value behind the parameter
  function NextParam: string;
  begin
    Inc(I);
    Result := ParamStr(I);
  end;

begin
  Script := ExpandFileName(ParamStr(2));
  TimeLimit := DefaultTimeLimit;
  Arguments := '';
  ErrorScript := Default (TErrorScript);
  I := 3;
  while I <= ParamCount do
  begin
    S := ParamStr(I);
    if SameText(S, TimeLimitParam) then
      TimeLimit := StrToIntDef(NextParam, DefaultTimeLimit)
    else if SameText(S, ErrorScriptParam) then
      ErrorScript.Filename := NextParam
    else if SameText(S, ErrorApprovedParam) then
      ErrorScript.Approved := NextParam
    else if SameText(S, RepeatParam) then
      ErrorScript.RepeatEvery := StrToIntDef(NextParam, 0)
    else
      Arguments := Arguments + Quote(S);
    Inc(I);
  end;

  Started := Now;
  Key := GetScheduleKey(Script);
  Folder := RunsFolder + 'schedule ' + Key + ' ' +
    FormatDateTime('yyyymmdd-hhnnss-zzz', Started) + '\';
  ForceDirectories(Folder);
  State := TJSONObject.Create;
  try
    State.AddPair('script', Script);
    State.AddPair('started', DateToISO8601(Started, False));
    SaveJson(Folder + StateFile, State);

    Run := RunScript(Script, Arguments, Folder + LogName, Folder + ResultFile,
      TimeLimit);
    State.AddPair('ended', DateToISO8601(Now, False));
    State.AddPair('success', TJSONBool.Create(Run.IsOk));
    if Run.Message <> '' then
      State.AddPair('message', Run.Message);
    SaveJson(Folder + StateFile, State);

    try
      Report := ReportResult(Script, Folder, Folder + LogName, Started, Run,
        ErrorScript);
    except
      on E: Exception do
      begin
        Report.State := '?';
        Report.IsOk := False;
        Report.Error := E.Message;
      end;
    end;
    if Report.State <> '' then
    begin
      Item := TJSONObject.Create;
      State.AddPair('report', Item);
      Item.AddPair('state', Report.State);
      Item.AddPair('success', TJSONBool.Create(Report.IsOk));
      if Report.Error <> '' then
        Item.AddPair('message', Report.Error);
      SaveJson(Folder + StateFile, State);
    end;
  finally
    State.Free;
  end;
  DeleteOldRuns(Key);
  Result := Integer(Run.ExitCode);
end;

end.
