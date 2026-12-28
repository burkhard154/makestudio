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
  System.SysUtils, Winapi.ActiveX, JclAnsiStrings, msSchedule, msScheduledRun,
  msScheduleMessage, msScheduleText;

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
  stdScheduleRepeatAlone = '/repeat is only possible together with /on-error';

procedure Print(const AText: string);
begin
  Writeln(StrAnsiToOem(AText));
end;

procedure PrintLines(const ALines: TArray<string>);
var
  S: string;
begin
  for S in ALines do
    Print(S);
end;

procedure PrintErrorScript;
begin
  PrintLines(ErrorScriptText(LoadErrorScript));
end;

procedure PrintSchedule(const ASchedule: TSchedule);
begin
  PrintLines(ScheduleText(ASchedule, GetLastRun(ASchedule.Script)));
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
  ASchedule.IsEnabled := True;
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
