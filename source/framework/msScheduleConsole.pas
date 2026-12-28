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
  msScheduledRun;

resourcestring
  stdScheduleParameters = 'Parameters:' + sLineBreak +
    'ms /schedule add <file> every <time> [at 06:00] [options] ' +
    '[NAME=value ...]' + sLineBreak +
    'ms /schedule add <file> weekly mon,fri at 06:00 [options] ' +
    '[NAME=value ...]' + sLineBreak +
    'ms /schedule list' + sLineBreak +
    'ms /schedule run <file>       start it now' + sLineBreak +
    'ms /schedule remove <file>' + sLineBreak +
    '<time>: for example 15m, 1h, 1d' + sLineBreak +
    'Options:' + sLineBreak +
    '/time-limit <time>    end the script after this time, default 12h' +
    sLineBreak +
    '/only-approved        does not start any more after a change of the script';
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

procedure Print(const AText: string);
begin
  Writeln(StrAnsiToOem(AText));
end;

function TimeText(ATime: TDateTime): string;
begin
  Result := FormatDateTime('yyyy"-"mm"-"dd hh":"nn', ATime);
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
    Print('  ' + Run.LogFile);
  end;
end;

function ReadAdd(out ASchedule: TSchedule; out AOnlyApproved: Boolean): Boolean;
var
  I: Integer;
  S: string;
  Words: TArray<string>;
begin
  Result := False;
  ASchedule := Default (TSchedule);
  ASchedule.Script := ParamStr(3);
  ASchedule.TimeLimit := DefaultTimeLimit;
  AOnlyApproved := False;
  Words := nil;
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
    else if S.StartsWith('/') then
      Exit
    else if S.IndexOf('=') > 0 then
      ASchedule.Inputs := ASchedule.Inputs + [S]
    else
      Words := Words + [S];
    Inc(I);
  end;
  ASchedule.Time.Read(Words);
  Result := True;
end;

function RunScheduleCommand: Integer;
var
  Command, Script: string;
  Schedule: TSchedule;
  Schedules: TArray<TSchedule>;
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
