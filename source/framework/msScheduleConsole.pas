(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

"ms /schedule ...": schedules for scripts on the command line
-----------------------------------------------------------------------------*)

unit msScheduleConsole;

interface

// Returns the exit code
function RunScheduleCommand: Integer;

implementation

uses
  System.SysUtils, System.StrUtils, Winapi.ActiveX, JclAnsiStrings, msSchedule,
  msScheduledRun, msScheduleMessage;

resourcestring
  stdScheduleParameters = 'Parameters:' + sLineBreak +
    'ms /schedule add <file> every <time> [at 06:00] [options] ' +
    '[NAME=value ...]' + sLineBreak +
    'ms /schedule add <file> weekly mon,fri at 06:00 [options] ' +
    '[NAME=value ...]' + sLineBreak +
    'ms /schedule list' + sLineBreak +
    'ms /schedule run <file>       start it now' + sLineBreak +
    'ms /schedule remove <file>' + sLineBreak +
    'ms /schedule on-error                    show what happens after an error' +
    sLineBreak +
    'ms /schedule on-error <file> [options] [NAME=value ...]' + sLineBreak +
    '                              start this script after an error' +
    sLineBreak +
    'ms /schedule on-error off     notification of Windows' + sLineBreak +
    '<time>: for example 15m, 1h, 1d' + sLineBreak +
    'Options:' + sLineBreak +
    '/time-limit <time>    end the script after this time, default 12h' +
    sLineBreak +
    '/only-approved        does not start any more after a change of the script'
    + sLineBreak +
    '/on-error <file>      another script after an error, only for this one' +
    sLineBreak +
    '/repeat <time>        report the same error again after this time';
  stdScheduleAdded = 'Added: %s';
  stdScheduleChanged = 'Changed: %s';
  stdScheduleRemoved = 'Removed: %s';
  stdScheduleStarted = 'Started: %s' + sLineBreak +
    'See the result with "ms /schedule list"';
  stdScheduleNone = 'There are no schedules';
  stdScheduleNext = 'next start %s';
  stdScheduleDisabled = 'disabled in the Task Scheduler';
  stdScheduleNoNext = 'no next start';
  stdScheduleMissed = '%d starts were missed';
  stdScheduleNever = 'not started yet';
  stdScheduleRunning = 'running since %s';
  stdScheduleOk = 'last run %s: successful';
  stdScheduleFailed = 'last run %s: error: %s';
  stdScheduleStopped = 'last run %s: was ended';
  stdScheduleNotStarted = 'last start %s: Windows could not start it (0x%x)';
  stdScheduleGone = 'the file does not exist any more';
  stdScheduleApproved = 'only approved';
  stdScheduleLimitText = 'time limit %s';
  stdScheduleOnError = 'After an error: %s';
  stdScheduleOnErrorOwn = 'after an error: %s';
  stdScheduleOnErrorNone = 'After an error: notification of Windows';
  stdScheduleRepeatText = 'again every %s';
  stdScheduleSent = 'message was sent (%s)';
  stdScheduleNotSent = 'the message about it failed: %s';
  stdScheduleRepeatAlone = '/repeat is only possible together with /on-error';

procedure Print(const AText: string);
begin
  Writeln(StrAnsiToOem(AText));
end;

function TimeText(ATime: TDateTime): string;
begin
  Result := FormatDateTime('yyyy"-"mm"-"dd hh":"nn', ATime);
end;

function ErrorScriptText(const AFormat: string; const AScript: TErrorScript)
  : string;
begin
  Result := Format(AFormat, [AScript.Filename]);
  if AScript.RepeatEvery > 0 then
    Result := Result + ', ' + Format(stdScheduleRepeatText,
      [DurationText(AScript.RepeatEvery)]);
  if AScript.Approved <> '' then
    Result := Result + ', ' + stdScheduleApproved;
end;

procedure PrintErrorScript;
var
  Script: TErrorScript;
  S: string;
begin
  Script := LoadErrorScript;
  if Script.Filename = '' then
    Print(stdScheduleOnErrorNone)
  else
  begin
    Print(ErrorScriptText(stdScheduleOnError, Script));
    if not FileExists(Script.Filename) then
      Print('  ' + stdScheduleGone);
    for S in Script.Inputs do
      Print('  ' + S);
  end;
end;

// Windows has tried to start the task, but there is no folder of a run
function IsNotStarted(const ASchedule: TSchedule; const ARun: TScheduledRun)
  : Boolean;
const
  Tolerance = 2 / SecsPerDay;
  // codes like "is running" or "has not run yet"
  FirstStateCode = $41300;
  LastStateCode = $413FF;
begin
  Result := (ASchedule.LastStart > 0) and not ASchedule.IsRunning and
    ((ARun.Folder = '') or (ARun.Started < ASchedule.LastStart - Tolerance)) and
    (ASchedule.LastCode <> 0) and ((ASchedule.LastCode < FirstStateCode) or
    (ASchedule.LastCode > LastStateCode));
end;

procedure PrintSchedule(const ASchedule: TSchedule);
var
  Run: TScheduledRun;
  S: string;
begin
  Print(ASchedule.Script);
  S := ASchedule.Time.Text;
  if ASchedule.TimeLimit <> DefaultTimeLimit then
    S := S + ', ' + Format(stdScheduleLimitText,
      [DurationText(ASchedule.TimeLimit)]);
  if ASchedule.Approved <> '' then
    S := S + ', ' + stdScheduleApproved;
  Print('  ' + S);
  for S in ASchedule.Inputs do
    Print('  ' + S);
  if ASchedule.OnError.Filename <> '' then
    Print('  ' + ErrorScriptText(stdScheduleOnErrorOwn, ASchedule.OnError));

  if not FileExists(ASchedule.Script) then
    Print('  ' + stdScheduleGone);
  if not ASchedule.IsEnabled then
    S := stdScheduleDisabled
  else if ASchedule.NextStart = 0 then
    S := stdScheduleNoNext
  else
    S := Format(stdScheduleNext, [TimeText(ASchedule.NextStart)]);
  if ASchedule.MissedStarts > 0 then
    S := S + ', ' + Format(stdScheduleMissed, [ASchedule.MissedStarts]);
  Print('  ' + S);

  Run := GetLastRun(ASchedule.Script);
  if IsNotStarted(ASchedule, Run) then
    Print('  ' + Format(stdScheduleNotStarted, [TimeText(ASchedule.LastStart),
      ASchedule.LastCode]))
  else if Run.Folder = '' then
    Print('  ' + stdScheduleNever)
  else
  begin
    if not Run.IsFinished then
      S := Format(IfThen(ASchedule.IsRunning, stdScheduleRunning,
        stdScheduleStopped), [TimeText(Run.Started)])
    else if Run.IsOk then
      S := Format(stdScheduleOk, [TimeText(Run.Started)])
    else
      S := Format(stdScheduleFailed, [TimeText(Run.Started),
        Run.Message.Replace(#13, '').Replace(#10, sLineBreak + '    ')]);
    Print('  ' + S);
    if (Run.Report.State <> '') and Run.Report.IsOk then
      Print('  ' + Format(stdScheduleSent, [Run.Report.State]))
    else if Run.Report.State <> '' then
      Print('  ' + Format(stdScheduleNotSent, [Run.Report.Error.Replace(#13, '')
        .Replace(#10, sLineBreak + '    ')]));
    Print('  ' + Run.LogFile);
  end;
end;

// Options and inputs of "add" and "on-error". False: something is unknown
function ReadParams(out ASchedule: TSchedule; out AOnlyApproved: Boolean;
  out AWords: TArray<string>): Boolean;
var
  I: Integer;
  S: string;
begin
  Result := False;
  ASchedule := Default (TSchedule);
  ASchedule.Script := ParamStr(3);
  ASchedule.TimeLimit := DefaultTimeLimit;
  AOnlyApproved := False;
  AWords := nil;
  I := 4;
  while I <= ParamCount do
  begin
    S := ParamStr(I);
    if SameText(S, TimeLimitParam) and (I < ParamCount) then
    begin
      Inc(I);
      ASchedule.TimeLimit := ReadDuration(ParamStr(I));
    end
    else if SameText(S, '/only-approved') then
      AOnlyApproved := True
    else if SameText(S, RepeatParam) and (I < ParamCount) then
    begin
      Inc(I);
      ASchedule.OnError.RepeatEvery := ReadDuration(ParamStr(I));
      if ASchedule.OnError.RepeatEvery = 0 then
        ASchedule.OnError.RepeatEvery := -1; // is refused later
    end
    else if SameText(S, ErrorScriptParam) and (I < ParamCount) and
      (ASchedule.OnError.Filename = '') then
    begin
      Inc(I);
      ASchedule.OnError.Filename := ParamStr(I);
    end
    else if S.StartsWith('/') then
      Exit
    else if S.IndexOf('=') > 0 then
      ASchedule.Inputs := ASchedule.Inputs + [S]
    else
      AWords := AWords + [S];
    Inc(I);
  end;
  Result := True;
end;

function ReadAdd(out ASchedule: TSchedule; out AOnlyApproved: Boolean): Boolean;
var
  Words: TArray<string>;
begin
  Result := ReadParams(ASchedule, AOnlyApproved, Words);
  if not Result then
    Exit;
  if (ASchedule.OnError.RepeatEvery <> 0) and (ASchedule.OnError.Filename = '')
  then
    raise EScheduleError.Create(stdScheduleRepeatAlone);
  ASchedule.Time.Read(Words);
end;

function ReadErrorScript(out AScript: TErrorScript; out AOnlyApproved: Boolean)
  : Boolean;
var
  Schedule: TSchedule;
  Words: TArray<string>;
begin
  Result := ReadParams(Schedule, AOnlyApproved, Words) and (Words = nil) and
    (Schedule.OnError.Filename = '') and
    (Schedule.TimeLimit = DefaultTimeLimit);
  AScript := Schedule.OnError;
  AScript.Filename := Schedule.Script;
  AScript.Inputs := Schedule.Inputs;
end;

function RunScheduleCommand: Integer;
var
  Command, Script: string;
  Schedule: TSchedule;
  Schedules: TArray<TSchedule>;
  ErrorScript: TErrorScript;
  IsOnlyApproved: Boolean;
begin
  Result := 0;
  CoInitialize(nil);
  Command := ParamStr(2);
  Script := ParamStr(3);
  if SameText(Command, 'list') and (ParamCount = 2) then
  begin
    Schedules := ListSchedules;
    if Schedules = nil then
      Print(stdScheduleNone);
    for Schedule in Schedules do
      PrintSchedule(Schedule);
    if Schedules <> nil then
      PrintErrorScript;
    Exit;
  end;
  if SameText(Command, 'on-error') then
  begin
    ErrorScript := Default (TErrorScript);
    if ParamCount = 2 then
      PrintErrorScript
    else if SameText(Script, 'off') and (ParamCount = 3) then
    begin
      SetErrorScript(ErrorScript, GetCurrentDir, False);
      PrintErrorScript;
    end
    else if not Script.StartsWith('/') and ReadErrorScript(ErrorScript,
      IsOnlyApproved) then
    begin
      SetErrorScript(ErrorScript, GetCurrentDir, IsOnlyApproved);
      PrintErrorScript;
    end
    else
    begin
      Print(stdScheduleParameters);
      Result := 1;
    end;
    Exit;
  end;

  if (Script <> '') and not Script.StartsWith('/') then
  begin
    Script := ExpandFileName(Script);
    if SameText(Command, 'add') and ReadAdd(Schedule, IsOnlyApproved) then
    begin
      if AddSchedule(Schedule, GetCurrentDir, IsOnlyApproved) then
        Print(Format(stdScheduleChanged, [Script]))
      else
        Print(Format(stdScheduleAdded, [Script]));
      for Schedule in ListSchedules do
        if SameFileName(Schedule.Script, Script) then
          PrintSchedule(Schedule);
      Exit;
    end;
    if SameText(Command, 'remove') and (ParamCount = 3) then
    begin
      RemoveSchedule(Script);
      Print(Format(stdScheduleRemoved, [Script]));
      Exit;
    end;
    if SameText(Command, 'run') and (ParamCount = 3) then
    begin
      StartSchedule(Script);
      Print(Format(stdScheduleStarted, [Script]));
      Exit;
    end;
  end;
  Print(stdScheduleParameters);
  Result := 1;
end;

end.
