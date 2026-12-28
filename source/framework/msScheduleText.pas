(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Schedules as text, for the command line and the dialog
-----------------------------------------------------------------------------*)

unit msScheduleText;

interface

uses
  msSchedule, msScheduledRun, msScheduleMessage;

type
  TScheduleState = (ssNever, ssNotStarted, ssRunning, ssStopped, ssOk,
    ssFailed);

function GetScheduleState(const ASchedule: TSchedule;
  const ARun: TScheduledRun): TScheduleState;
// The first line is the file, the others begin with spaces
function ScheduleText(const ASchedule: TSchedule; const ARun: TScheduledRun)
  : TArray<string>;
// What happens after an error of a schedule without a script of its own
function ErrorScriptText(const AScript: TErrorScript): TArray<string>;
function TimeText(ATime: TDateTime): string;

implementation

uses
  System.SysUtils;

resourcestring
  stdScheduleNext = 'next start %s';
  stdScheduleDisabled = 'switched off';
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
  stdScheduleSent = 'message "%s" was sent';
  stdScheduleNotSent = 'the message about it failed: %s';

function TimeText(ATime: TDateTime): string;
begin
  Result := FormatDateTime('yyyy"-"mm"-"dd hh":"nn', ATime);
end;

function Indent(const AText: string): string;
begin
  Result := AText.Replace(#13, '').Replace(#10, sLineBreak + '    ');
end;

function MessageText(const AFormat: string; const AScript: TErrorScript)
  : string;
begin
  Result := Format(AFormat, [AScript.Filename]);
  if AScript.RepeatEvery > 0 then
    Result := Result + ', ' + Format(stdScheduleRepeatText,
      [DurationText(AScript.RepeatEvery)]);
  if AScript.Approved <> '' then
    Result := Result + ', ' + stdScheduleApproved;
end;

function ErrorScriptText(const AScript: TErrorScript): TArray<string>;
var
  S: string;
begin
  if AScript.Filename = '' then
    Exit(TArray<string>.Create(stdScheduleOnErrorNone));
  Result := [MessageText(stdScheduleOnError, AScript)];
  if not FileExists(AScript.Filename) then
    Result := Result + ['  ' + stdScheduleGone];
  for S in AScript.Inputs do
    Result := Result + ['  ' + S];
end;

function GetScheduleState(const ASchedule: TSchedule;
  const ARun: TScheduledRun): TScheduleState;
const
  Tolerance = 2 / SecsPerDay;
  // codes like "is running" or "has not run yet"
  FirstStateCode = $41300;
  LastStateCode = $413FF;
begin
  // Windows has tried to start the task, but there is no folder of a run
  if (ASchedule.LastStart > 0) and not ASchedule.IsRunning and
    ((ARun.Folder = '') or (ARun.Started < ASchedule.LastStart - Tolerance)) and
    (ASchedule.LastCode <> 0) and ((ASchedule.LastCode < FirstStateCode) or
    (ASchedule.LastCode > LastStateCode)) then
    Result := ssNotStarted
  else if ARun.Folder = '' then
    Result := ssNever
  else if ARun.IsFinished and ARun.IsOk then
    Result := ssOk
  else if ARun.IsFinished then
    Result := ssFailed
  else if ASchedule.IsRunning then
    Result := ssRunning
  else
    Result := ssStopped;
end;

function ScheduleText(const ASchedule: TSchedule; const ARun: TScheduledRun)
  : TArray<string>;
var
  S: string;

  procedure Add(const AText: string);
  begin
    Result := Result + ['  ' + AText];
  end;

begin
  Result := [ASchedule.Script];
  S := ASchedule.Time.Text;
  if ASchedule.TimeLimit <> DefaultTimeLimit then
    S := S + ', ' + Format(stdScheduleLimitText,
      [DurationText(ASchedule.TimeLimit)]);
  if ASchedule.Approved <> '' then
    S := S + ', ' + stdScheduleApproved;
  Add(S);
  for S in ASchedule.Inputs do
    Add(S);
  if ASchedule.OnError.Filename <> '' then
    Add(MessageText(stdScheduleOnErrorOwn, ASchedule.OnError));

  if not FileExists(ASchedule.Script) then
    Add(stdScheduleGone);
  if not ASchedule.IsEnabled then
    S := stdScheduleDisabled
  else if ASchedule.NextStart = 0 then
    S := stdScheduleNoNext
  else
    S := Format(stdScheduleNext, [TimeText(ASchedule.NextStart)]);
  if ASchedule.MissedStarts > 0 then
    S := S + ', ' + Format(stdScheduleMissed, [ASchedule.MissedStarts]);
  Add(S);

  case GetScheduleState(ASchedule, ARun) of
    ssNever:
      Add(stdScheduleNever);
    ssNotStarted:
      Add(Format(stdScheduleNotStarted, [TimeText(ASchedule.LastStart),
        ASchedule.LastCode]));
    ssRunning:
      Add(Format(stdScheduleRunning, [TimeText(ARun.Started)]));
    ssStopped:
      Add(Format(stdScheduleStopped, [TimeText(ARun.Started)]));
    ssOk:
      Add(Format(stdScheduleOk, [TimeText(ARun.Started)]));
    ssFailed:
      Add(Format(stdScheduleFailed, [TimeText(ARun.Started),
        Indent(ARun.Message)]));
  end;
  if GetScheduleState(ASchedule, ARun) in [ssNever, ssNotStarted] then
    Exit;
  if (ARun.Report.State <> '') and ARun.Report.IsOk then
    Add(Format(stdScheduleSent, [ARun.Report.State]))
  else if ARun.Report.State <> '' then
    Add(Format(stdScheduleNotSent, [Indent(ARun.Report.Error)]));
  Add(ARun.LogFile);
end;

end.
