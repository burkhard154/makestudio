(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Schedules for scripts: tasks in the folder "Make Studio" of the Windows Task
Scheduler. Everything is in the task, there is no other list.
See doc/schedule.md.
-----------------------------------------------------------------------------*)

unit msSchedule;

interface

uses
  System.SysUtils, msScheduleMessage;

type
  EScheduleError = class(Exception);

  TScheduleKind = (skOther, skMinutes, skDays, skWeekly);

  // When a script is started
  TScheduleTime = record
    Kind: TScheduleKind; // skOther: changed in the Task Scheduler
    Interval: Integer; // minutes or days
    Days: Integer; // weekly: 1 = Sunday, 2 = Monday, 4 = Tuesday ...
    HasTime: Boolean;
    Time: TDateTime; // without the date
    // "every 15m|1h|1d [at 06:00]" or "weekly mon,fri at 06:00"
    procedure Read(const AWords: TArray<string>);
    function Text: string;
    // Beginning of the repetition. For minutes and hours it is in the past, so
    // the first start follows within one interval
    function GetStart(ANow: TDateTime): TDateTime;
  end;

  TSchedule = record
    Script: string;
    Time: TScheduleTime;
    TimeLimit: Integer; // minutes
    Approved: string; // checksum, empty = also after a change
    Inputs: TArray<string>; // NAME=value
    OnError: TErrorScript; // without a filename: the common one
    IsEnabled: Boolean;
    // only read
    IsRunning: Boolean;
    NextStart: TDateTime; // 0 = none
    LastStart: TDateTime; // 0 = none
    LastCode: Cardinal; // of the Task Scheduler
    MissedStarts: Integer;
  end;

// Checks the inputs, files become complete paths. A schedule for the same
// script is replaced, then the result is True. Its times are kept if they are
// skOther
function AddSchedule(ASchedule: TSchedule; const ADir: string;
  AOnlyApproved: Boolean): Boolean;
function ListSchedules: TArray<TSchedule>;
function HasSchedule(const AScript: string): Boolean;
// Checks the script and sets it for all schedules without their own one
procedure SetErrorScript(AScript: TErrorScript; const ADir: string;
  AOnlyApproved: Boolean);
procedure RemoveSchedule(const AScript: string);
procedure StartSchedule(const AScript: string);
// 30m, 12h, 1d. Returns minutes
function ReadDuration(const AText: string): Integer;
function DurationText(AMinutes: Integer): string;

implementation

uses
  System.Classes, System.StrUtils, System.Variants, System.DateUtils,
  System.Math, System.Win.ComObj, Winapi.ActiveX, Winapi.Windows, msInputs,
  msDescribe, msApproval, msSecrets, msScheduledRun;

resourcestring
  stdScheduleTimeUnknown = 'When? Possible are "every 15m", "every 1h at ' +
    '06:00", "every 1d at 06:00" and "weekly mon,fri at 06:00"';
  stdScheduleDuration = '"%s" is not possible. Examples are 15m, 1h and 1d';
  stdScheduleClock = '"%s" is not a time. An example is 06:00';
  stdScheduleInterval = 'The time between two starts can be 1 minute to 30 days';
  stdScheduleLimit = 'The time limit can be 1 minute to 30 days';
  stdScheduleRepeat = 'The time until the same error is reported again can ' +
    'be 1 minute to 30 days';
  stdScheduleNoFile = 'The file "%s" does not exist';
  stdScheduleUnknown = 'There is no schedule for "%s"';
  stdScheduleInput = 'Unknown input "%s"';
  stdScheduleInputTwice = 'The input "%s" is given twice';
  stdScheduleInputMissing = 'The input "%s" is missing';
  stdScheduleSecret = '"%s" is a password and cannot be given here. Store it ' +
    'with "ms /secret set %s"';
  stdScheduleSecretMissing = 'The password "%s" is not stored. Use "ms ' +
    '/secret set %0:s"';
  stdScheduleValue = 'The value of "%s" cannot be used here: quotes, several ' +
    'lines, $( and %%NAME%% are not possible. Write it into a script which ' +
    'starts this one with "run"';
  stdSchedulePath = 'The path "%s" cannot be used here because of %% or $(';
  stdScheduleFilesUnknown = '/only-approved is not possible, because some ' +
    'files are only known during the run: %s';

const
  DayNames: array [0 .. 6] of string = ('sun', 'mon', 'tue', 'wed', 'thu',
    'fri', 'sat');
  MaxMinutes = 30 * 24 * 60;

  // Task Scheduler
  TRIGGER_TIME = 1;
  TRIGGER_DAILY = 2;
  TRIGGER_WEEKLY = 3;
  ACTION_EXEC = 0;
  CREATE_OR_UPDATE = 6;
  LOGON_INTERACTIVE_TOKEN = 3;
  INSTANCES_IGNORE_NEW = 2;
  STATE_RUNNING = 4;
  WITH_HIDDEN = 1;
  PRIORITY_NORMAL = 5; // the default is below other programs

{ Times }

function ReadDuration(const AText: string): Integer;
var
  Factor: Integer;
begin
  Factor := 0;
  if AText <> '' then
    case AText[Length(AText)] of
      'm', 'M':
        Factor := 1;
      'h', 'H':
        Factor := 60;
      'd', 'D':
        Factor := 24 * 60;
    end;
  if (Factor = 0) or (Length(AText) > 6) or
    not CharInSet(AText[1], ['0' .. '9']) or
    not TryStrToInt(AText.Substring(0, Length(AText) - 1), Result) then
    raise EScheduleError.CreateFmt(stdScheduleDuration, [AText]);
  Result := Result * Factor;
end;

function DurationText(AMinutes: Integer): string;
begin
  if AMinutes mod (24 * 60) = 0 then
    Result := IntToStr(AMinutes div (24 * 60)) + 'd'
  else if AMinutes mod 60 = 0 then
    Result := IntToStr(AMinutes div 60) + 'h'
  else
    Result := IntToStr(AMinutes) + 'm';
end;

function ReadTime(const AText: string): TDateTime;
var
  Parts: TArray<string>;
  Hour, Minute: Integer;
begin
  Parts := AText.Split([':']);
  if (Length(Parts) <> 2) or (Length(Parts[1]) <> 2) or
    not TryStrToInt(Parts[0], Hour) or not TryStrToInt(Parts[1], Minute) or
    not InRange(Hour, 0, 23) or not InRange(Minute, 0, 59) then
    raise EScheduleError.CreateFmt(stdScheduleClock, [AText]);
  Result := EncodeTime(Hour, Minute, 0, 0);
end;

procedure TScheduleTime.Read(const AWords: TArray<string>);
var
  Day: string;
  I: Integer;
begin
  Self := Default (TScheduleTime);
  if not(Length(AWords) in [2, 4]) or (Length(AWords) = 4) and
    not SameText(AWords[2], 'at') then
    raise EScheduleError.Create(stdScheduleTimeUnknown);
  HasTime := Length(AWords) = 4;
  if HasTime then
    Time := ReadTime(AWords[3]);

  if SameText(AWords[0], 'every') then
  begin
    Kind := skMinutes;
    Interval := ReadDuration(AWords[1]);
    if not InRange(Interval, 1, MaxMinutes) then
      raise EScheduleError.Create(stdScheduleInterval);
    // whole days keep their time when the clocks change
    if Interval mod (24 * 60) = 0 then
    begin
      Kind := skDays;
      Interval := Interval div (24 * 60);
    end;
  end
  else if SameText(AWords[0], 'weekly') and HasTime then
  begin
    Kind := skWeekly;
    for Day in AWords[1].Split([',']) do
    begin
      I := IndexText(Day.Trim, DayNames);
      if I < 0 then
        raise EScheduleError.Create(stdScheduleTimeUnknown);
      Days := Days or (1 shl I);
    end;
  end
  else
    raise EScheduleError.Create(stdScheduleTimeUnknown);
end;

function TScheduleTime.Text: string;
var
  I: Integer;
begin
  case Kind of
    skMinutes:
      Result := 'every ' + DurationText(Interval);
    skDays:
      Result := 'every ' + IntToStr(Interval) + 'd';
    skWeekly:
      begin
        Result := '';
        // the week starts with Monday
        for I := 1 to 7 do
          if Days and (1 shl (I mod 7)) <> 0 then
            Result := Result + IfThen(Result <> '', ',') + DayNames[I mod 7];
        Result := 'weekly ' + Result;
      end;
  else
    Exit('as set in the Task Scheduler');
  end;
  if HasTime then
    Result := Result + ' at ' + FormatDateTime('hh":"nn', Time);
end;

function TScheduleTime.GetStart(ANow: TDateTime): TDateTime;
begin
  if not HasTime then
  begin
    Result := RecodeTime(ANow, HourOf(ANow), MinuteOf(ANow), 0, 0);
    if Kind = skDays then
      Result := IncDay(Result, Interval);
    Exit;
  end;
  Result := DateOf(ANow) + Time;
  if (Kind = skMinutes) and (Result > ANow) then
    Result := IncDay(Result, -1)
  else if (Kind <> skMinutes) and (Result <= ANow) then
    Result := IncDay(Result);
end;

{ Tasks }

function FolderName: string;
begin
  // for the tests
  Result := System.SysUtils.GetEnvironmentVariable
    ('MAKESTUDIO_SCHEDULE_FOLDER');
  if Result = '' then
    Result := 'Make Studio';
end;

function ConnectService: OleVariant;
begin
  Result := CreateOleObject('Schedule.Service');
  Result.Connect;
end;

// Unassigned if it does not exist
function GetFolder(const AService: OleVariant; ACanCreate: Boolean): OleVariant;
begin
  try
    Result := AService.GetFolder('\' + FolderName);
  except
    on E: EOleSysError do
      if HResultCode(E.ErrorCode) <> ERROR_FILE_NOT_FOUND then
        raise
      else if ACanCreate then
        Result := AService.GetFolder('\').CreateFolder(FolderName)
      else
        Result := Unassigned;
  end;
end;

// The same rules as ParamStr of Delphi: a quote cannot be written
function SplitArguments(const AText: string): TArray<string>;
var
  C: Char;
  S: string;
  IsQuoted, HasValue: Boolean;
begin
  Result := nil;
  S := '';
  IsQuoted := False;
  HasValue := False;
  for C in AText + ' ' do
    if C = '"' then
    begin
      IsQuoted := not IsQuoted;
      HasValue := True;
    end
    else if (C <= ' ') and not IsQuoted then
    begin
      if HasValue then
        Result := Result + [S];
      S := '';
      HasValue := False;
    end
    else
    begin
      S := S + C;
      HasValue := True;
    end;
end;

function JoinArguments(const ASchedule: TSchedule): string;
var
  S: string;
begin
  Result := ScheduledParam + ' "' + ASchedule.Script + '" ' + TimeLimitParam +
    ' ' + IntToStr(ASchedule.TimeLimit);
  if ASchedule.Approved <> '' then
    Result := Result + ' ' + ApprovedParam + ' ' + ASchedule.Approved;
  if ASchedule.OnError.Filename <> '' then
  begin
    Result := Result + ' ' + ErrorScriptParam + ' "' +
      ASchedule.OnError.Filename + '"';
    if ASchedule.OnError.Approved <> '' then
      Result := Result + ' ' + ErrorApprovedParam + ' ' +
        ASchedule.OnError.Approved;
    if ASchedule.OnError.RepeatEvery > 0 then
      Result := Result + ' ' + RepeatParam + ' ' +
        IntToStr(ASchedule.OnError.RepeatEvery);
  end;
  for S in ASchedule.Inputs do
    Result := Result + ' "' + S + '"';
end;

function ReadArguments(const AText: string; out ASchedule: TSchedule): Boolean;
var
  Words: TArray<string>;
  I: Integer;
begin
  ASchedule := Default (TSchedule);
  Words := SplitArguments(AText);
  Result := (Length(Words) > 1) and SameText(Words[0], ScheduledParam);
  if not Result then
    Exit;
  ASchedule.Script := Words[1];
  ASchedule.TimeLimit := DefaultTimeLimit;
  I := 2;
  while I <= High(Words) do
  begin
    if SameText(Words[I], TimeLimitParam) and (I < High(Words)) then
    begin
      Inc(I);
      ASchedule.TimeLimit := StrToIntDef(Words[I], DefaultTimeLimit);
    end
    else if SameText(Words[I], ApprovedParam) and (I < High(Words)) then
    begin
      Inc(I);
      ASchedule.Approved := Words[I];
    end
    else if SameText(Words[I], ErrorScriptParam) and (I < High(Words)) then
    begin
      Inc(I);
      ASchedule.OnError.Filename := Words[I];
    end
    else if SameText(Words[I], ErrorApprovedParam) and (I < High(Words)) then
    begin
      Inc(I);
      ASchedule.OnError.Approved := Words[I];
    end
    else if SameText(Words[I], RepeatParam) and (I < High(Words)) then
    begin
      Inc(I);
      ASchedule.OnError.RepeatEvery := StrToIntDef(Words[I], 0);
    end
    else
      ASchedule.Inputs := ASchedule.Inputs + [Words[I]];
    Inc(I);
  end;
end;

// PT15M, PT1H30M, P1D in minutes. 0 = something else
function ReadPeriod(const AText: string): Integer;
var
  C: Char;
  Number: Integer;
  IsTime: Boolean;
begin
  Result := 0;
  Number := 0;
  IsTime := False;
  for C in AText do
    case C of
      'P':
        ;
      'T':
        IsTime := True;
      '0' .. '9':
        Number := Number * 10 + Ord(C) - Ord('0');
      'D', 'H', 'M':
        begin
          if C = 'D' then
            Inc(Result, Number * 24 * 60)
          else if C = 'H' then
            Inc(Result, Number * 60)
          else if IsTime then
            Inc(Result, Number)
          else
            Exit(0);
          Number := 0;
        end;
    else
      Exit(0);
    end;
end;

function ReadTrigger(const ATriggers: OleVariant): TScheduleTime;
var
  Trigger: OleVariant;
  Start: TDateTime;
  S: string;
begin
  Result := Default (TScheduleTime);
  if ATriggers.Count <> 1 then
    Exit;
  Trigger := ATriggers.Item[1];
  // these cannot be written with the words of Make Studio
  if not Trigger.Enabled or (string(Trigger.EndBoundary) <> '') or
    (string(Trigger.Repetition.Duration) <> '') then
    Exit;
  // without a time zone it is the local time, "ReturnUTC" does not change it
  S := Trigger.StartBoundary;
  if not TryISO8601ToDate(S, Start, S.Substring(10).IndexOfAny(['Z', '+', '-'])
    < 0) then
    Exit;
  Result.HasTime := True;
  Result.Time := TimeOf(Start);
  case Integer(Trigger.Type) of
    TRIGGER_TIME:
      begin
        Result.Interval := ReadPeriod(string(Trigger.Repetition.Interval));
        if Result.Interval > 0 then
          Result.Kind := skMinutes;
      end;
    TRIGGER_DAILY:
      if string(Trigger.Repetition.Interval) = '' then
      begin
        Result.Kind := skDays;
        Result.Interval := Trigger.DaysInterval;
      end;
    TRIGGER_WEEKLY:
      if (string(Trigger.Repetition.Interval) = '') and
        (Integer(Trigger.WeeksInterval) = 1) then
      begin
        Result.Kind := skWeekly;
        Result.Days := Trigger.DaysOfWeek;
      end;
  end;
end;

function ReadDate(const AValue: OleVariant): TDateTime;
begin
  Result := VarToDateTime(AValue);
  if YearOf(Result) < 2000 then // never
    Result := 0;
end;

function ReadTask(const ATask: OleVariant; out ASchedule: TSchedule): Boolean;
var
  Definition: OleVariant;
begin
  Definition := ATask.Definition;
  Result := (Definition.Actions.Count = 1) and
    (Integer(Definition.Actions.Item[1].Type) = ACTION_EXEC) and
    ReadArguments(string(Definition.Actions.Item[1].Arguments), ASchedule) and
    // an administrator also sees the tasks of other users. The name contains
    // the user
    SameText(string(ATask.Name), GetScheduleKey(ASchedule.Script));
  if not Result then
    Exit;
  ASchedule.Time := ReadTrigger(Definition.Triggers);
  ASchedule.IsEnabled := ATask.Enabled;
  ASchedule.IsRunning := Integer(ATask.State) = STATE_RUNNING;
  ASchedule.NextStart := ReadDate(ATask.NextRunTime);
  ASchedule.LastStart := ReadDate(ATask.LastRunTime);
  // the number has a sign in the interface of Windows
  ASchedule.LastCode := Cardinal(Integer(ATask.LastTaskResult));
  ASchedule.MissedStarts := ATask.NumberOfMissedRuns;
end;

// Unassigned if there is none
function FindTask(const AFolder: OleVariant; const AScript: string): OleVariant;
var
  Tasks: OleVariant;
  Schedule: TSchedule;
  I: Integer;
begin
  Result := Unassigned;
  if VarIsEmpty(AFolder) then
    Exit;
  Tasks := AFolder.GetTasks(WITH_HIDDEN);
  for I := 1 to Tasks.Count do
    if ReadTask(Tasks.Item[I], Schedule) and
      SameFileName(Schedule.Script, AScript) then
      Exit(Tasks.Item[I]);
end;

function ListSchedules: TArray<TSchedule>;
var
  Folder, Tasks: OleVariant;
  Schedule: TSchedule;
  I: Integer;
begin
  Result := nil;
  Folder := GetFolder(ConnectService, False);
  if VarIsEmpty(Folder) then
    Exit;
  Tasks := Folder.GetTasks(WITH_HIDDEN);
  for I := 1 to Tasks.Count do
    if ReadTask(Tasks.Item[I], Schedule) then
      Result := Result + [Schedule];
end;

function HasSchedule(const AScript: string): Boolean;
begin
  Result := not VarIsEmpty(FindTask(GetFolder(ConnectService, False),
    ExpandFileName(AScript)));
end;

procedure RemoveSchedule(const AScript: string);
var
  Service, Folder, Task: OleVariant;
begin
  Service := ConnectService;
  Folder := GetFolder(Service, False);
  Task := FindTask(Folder, ExpandFileName(AScript));
  if VarIsEmpty(Task) then
    raise EScheduleError.CreateFmt(stdScheduleUnknown, [AScript]);
  Folder.DeleteTask(Task.Name, 0);
  DeleteReport(ExpandFileName(AScript));
  if (Folder.GetTasks(WITH_HIDDEN).Count = 0) and
    (Folder.GetFolders(0).Count = 0) then
    try
      Service.GetFolder('\').DeleteFolder(FolderName, 0);
    except
      on E: EOleError do; // tasks of other users, they are not visible here
    end;
end;

procedure StartSchedule(const AScript: string);
var
  Task: OleVariant;
begin
  Task := FindTask(GetFolder(ConnectService, False), ExpandFileName(AScript));
  if VarIsEmpty(Task) then
    raise EScheduleError.CreateFmt(stdScheduleUnknown, [AScript]);
  Task.Run(Unassigned);
end;

{ Add }

// Windows replaces both in the arguments of a task
function HasPlaceholder(const S: string): Boolean;
begin
  Result := S.Contains('$(') or (S.IndexOf('%') <> S.LastIndexOf('%'));
end;

// AGiven: names of inputs which Make Studio sets. AIsTask: the values become
// arguments of a task
procedure CheckInputs(const AScript: string; var AInputs: TArray<string>;
  const ADir: string; const AGiven: array of string; AIsTask: Boolean);
var
  Descriptions: TArray<TInputDescription>;
  D: TInputDescription;
  Names: TStringList;
  I, J: Integer;
  Name, Value: string;
begin
  Descriptions := ReadInputs(AScript);
  Names := TStringList.Create;
  try
    for Name in AGiven do
      Names.Add(Name);
    for I := 0 to High(AInputs) do
    begin
      Name := AInputs[I].Substring(0, AInputs[I].IndexOf('='));
      Value := AInputs[I].Substring(Length(Name) + 1);
      if Names.IndexOf(Name) >= 0 then
        raise EScheduleError.CreateFmt(stdScheduleInputTwice, [Name]);
      Names.Add(Name);
      J := High(Descriptions);
      while (J >= 0) and (Descriptions[J].IsResult or
        not SameText(Descriptions[J].Name, Name)) do
        Dec(J);
      if J < 0 then
        raise EScheduleError.CreateFmt(stdScheduleInput, [Name]);
      D := Descriptions[J];
      if D.IsSecret then
        raise EScheduleError.CreateFmt(stdScheduleSecret, [Name, D.StoredName]);
      // also checks the value
      Value := VarToStr(ConvertInput(D, Value, ADir));
      if D.DataType = itBool then
        Value := LowerCase(Value);
      if AIsTask and ((Value.IndexOfAny(['"', #10, #13]) >= 0) or
        HasPlaceholder(Value)) then
        raise EScheduleError.CreateFmt(stdScheduleValue, [Name]);
      AInputs[I] := D.Name + '=' + Value;
    end;

    for D in Descriptions do
      if D.IsInput and not D.HasDefault and (Names.IndexOf(D.Name) < 0) then
        raise EScheduleError.CreateFmt(stdScheduleInputMissing, [D.Name])
      else if D.IsSecret and not D.Optional and not IsSecretStored(D.StoredName)
      then
        raise EScheduleError.CreateFmt(stdScheduleSecretMissing,
          [D.StoredName]);
  finally
    Names.Free;
  end;
end;

function GetChecksum(const AScript: string): string;
var
  Files: TScriptFiles;
begin
  Files := TScriptFiles.Create(AScript);
  try
    if Files.Unknown <> nil then
      raise EScheduleError.CreateFmt(stdScheduleFilesUnknown,
        [string.Join(', ', Files.Unknown)]);
    Result := Files.Checksum;
  finally
    Files.Free;
  end;
end;

procedure CheckErrorScript(var AScript: TErrorScript; const ADir: string;
  AOnlyApproved, AIsTask: Boolean);
begin
  AScript.Filename := ExpandFileName(AScript.Filename);
  if not FileExists(AScript.Filename) then
    raise EScheduleError.CreateFmt(stdScheduleNoFile, [AScript.Filename]);
  if AIsTask and HasPlaceholder(AScript.Filename) then
    raise EScheduleError.CreateFmt(stdSchedulePath, [AScript.Filename]);
  if not InRange(AScript.RepeatEvery, 0, MaxMinutes) then
    raise EScheduleError.Create(stdScheduleRepeat);
  CheckInputs(AScript.Filename, AScript.Inputs, ADir, MessageInputs, AIsTask);
  AScript.Approved := '';
  if AOnlyApproved then
    AScript.Approved := GetChecksum(AScript.Filename);
end;

procedure SetErrorScript(AScript: TErrorScript; const ADir: string;
  AOnlyApproved: Boolean);
begin
  if AScript.Filename <> '' then
    CheckErrorScript(AScript, ADir, AOnlyApproved, False);
  SaveErrorScript(AScript);
end;

procedure AddTrigger(const ADefinition: OleVariant; const ATime: TScheduleTime);
var
  Trigger: OleVariant;
begin
  case ATime.Kind of
    skMinutes:
      begin
        Trigger := ADefinition.Triggers.Create(TRIGGER_TIME);
        Trigger.Repetition.Interval := Format('PT%dM', [ATime.Interval]);
      end;
    skDays:
      begin
        Trigger := ADefinition.Triggers.Create(TRIGGER_DAILY);
        Trigger.DaysInterval := ATime.Interval;
      end;
    skWeekly:
      begin
        Trigger := ADefinition.Triggers.Create(TRIGGER_WEEKLY);
        Trigger.WeeksInterval := 1;
        Trigger.DaysOfWeek := ATime.Days;
      end;
  else
    raise EScheduleError.Create(stdScheduleTimeUnknown);
  end;
  Trigger.StartBoundary := FormatDateTime('yyyy"-"mm"-"dd"T"hh":"nn":"ss',
    ATime.GetStart(Now));
end;

function AddSchedule(ASchedule: TSchedule; const ADir: string;
  AOnlyApproved: Boolean): Boolean;
var
  Folder, Service, Task, Definition, Action: OleVariant;
  Filename: string;
begin
  ASchedule.Script := ExpandFileName(ASchedule.Script);
  if not FileExists(ASchedule.Script) then
    raise EScheduleError.CreateFmt(stdScheduleNoFile, [ASchedule.Script]);
  if HasPlaceholder(ASchedule.Script) then
    raise EScheduleError.CreateFmt(stdSchedulePath, [ASchedule.Script]);
  if not InRange(ASchedule.TimeLimit, 1, MaxMinutes) then
    raise EScheduleError.Create(stdScheduleLimit);
  CheckInputs(ASchedule.Script, ASchedule.Inputs, ADir, [], True);
  if ASchedule.OnError.Filename <> '' then
    CheckErrorScript(ASchedule.OnError, ADir, AOnlyApproved, True);
  ASchedule.Approved := '';
  if AOnlyApproved then
    ASchedule.Approved := GetChecksum(ASchedule.Script);

  // has no console window
  Filename := ExtractFilePath(ParamStr(0)) + 'makestudio.exe';
  if not FileExists(Filename) then
    raise EScheduleError.CreateFmt(stdScheduleNoFile, [Filename]);

  Service := ConnectService;
  Task := FindTask(GetFolder(Service, False), ASchedule.Script);
  Result := not VarIsEmpty(Task);
  if Result and (ASchedule.Time.Kind = skOther) then
  begin
    Definition := Task.Definition;
    Definition.Actions.Clear;
  end
  else
  begin
    Definition := Service.NewTask(0);
    Definition.RegistrationInfo.Description := 'Make Studio: ' +
      ASchedule.Script;
    Definition.Settings.StartWhenAvailable := True;
    Definition.Settings.DisallowStartIfOnBatteries := False;
    Definition.Settings.StopIfGoingOnBatteries := False;
    Definition.Settings.MultipleInstances := INSTANCES_IGNORE_NEW;
    Definition.Settings.Priority := PRIORITY_NORMAL;
    AddTrigger(Definition, ASchedule.Time);
  end;
  Definition.Settings.Enabled := ASchedule.IsEnabled;
  // Make Studio ends the script itself and notes the reason
  Definition.Settings.ExecutionTimeLimit :=
    Format('PT%dM', [ASchedule.TimeLimit + MessageTimeLimit + 5]);
  Action := Definition.Actions.Create(ACTION_EXEC);
  Action.Path := Filename;
  Action.Arguments := JoinArguments(ASchedule);
  Action.WorkingDirectory := ExtractFileDir(ASchedule.Script);

  Folder := GetFolder(Service, True);
  Folder.RegisterTaskDefinition(GetScheduleKey(ASchedule.Script), Definition,
    CREATE_OR_UPDATE, Unassigned, Unassigned, LOGON_INTERACTIVE_TOKEN);
end;

end.
