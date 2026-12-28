(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Message after an error of a scheduled script: starts another script, or shows a
notification of Windows if there is none. What was reported is noted in a file
for each schedule, so the same error is not reported again and again.
See doc/schedule.md.
-----------------------------------------------------------------------------*)

unit msScheduleMessage;

interface

uses
  System.SysUtils;

const
  // Inputs which Make Studio sets, if the script declares them
  MessageInputs: array [0 .. 7] of string = ('SCRIPT', 'STATE', 'MESSAGE',
    'LINE', 'COMMAND', 'LOG', 'COMPUTER', 'TIME');
  MessageTimeLimit = 10; // minutes

type
  TErrorScript = record
    Filename: string; // empty: none
    Approved: string; // checksum, empty = also after a change
    RepeatEvery: Integer; // minutes, 0 = the same error is reported once
    Inputs: TArray<string>; // NAME=value
  end;

  TScriptResult = record
    IsOk: Boolean;
    Message: string;
    Command: string;
    Line: Integer; // 0: not known
    ExitCode: Cardinal;
  end;

  TMessageResult = record
    State: string; // failed, repeated, recovered. Empty: nothing to report
    IsOk: Boolean;
    Error: string;
  end;

// For all schedules without a script of their own
function LoadErrorScript: TErrorScript;
procedure SaveErrorScript(const AScript: TErrorScript);

// ALog: of the run. AErrorScript: of this schedule, or without a filename
function ReportResult(const AScript, AFolder, ALog: string; AStarted: TDateTime;
  const AResult: TScriptResult; AErrorScript: TErrorScript): TMessageResult;
// Forgets what was reported
procedure DeleteReport(const AScript: string);

implementation

uses
  System.Classes, System.StrUtils, System.JSON, System.IOUtils,
  System.DateUtils, System.RegularExpressions, Winapi.Windows, msScheduledRun,
  msDescribe, msInputs, msForEach, msNotification;

const
  SettingsName = 'schedule.json';
  MessageInputFile = 'message-inputs.json';
  MessageLog = 'message.txt';
  MessageResultFile = 'message.json';

  StateFailed = 'failed';
  StateRepeated = 'repeated';
  StateRecovered = 'recovered';

resourcestring
  stdNotifyFailed = 'Script failed: %s';
  stdNotifyRecovered = 'Script works again: %s';
  stdNotifyNoMessage = 'The message about it could not be sent: %s';

type
  // The error which is not solved yet
  TReport = record
    Exists: Boolean;
    IsSent: Boolean; // False: the message has failed
    IsKnown: Boolean; // the user knows this error or the one before
    Message: string;
    Sent: TDateTime; // start of the run
  end;

function SettingsFile: string;
begin
  Result := ExtractFilePath(ExcludeTrailingPathDelimiter(RunsFolder)) +
    SettingsName;
end;

function ReadJson(const AFilename: string): TJSONValue;
begin
  Result := nil;
  if FileExists(AFilename) then
    Result := TJSONObject.ParseJSONValue(TFile.ReadAllText(AFilename,
      TEncoding.UTF8));
end;

{ Settings }

function LoadErrorScript: TErrorScript;
var
  Json: TJSONValue;
  Inputs: TJSONArray;
  Item: TJSONValue;
begin
  Result := Default (TErrorScript);
  Json := ReadJson(SettingsFile);
  try
    if Json = nil then
      Exit;
    Json.TryGetValue<string>('on_error', Result.Filename);
    Json.TryGetValue<string>('approved', Result.Approved);
    Json.TryGetValue<Integer>('repeat', Result.RepeatEvery);
    if Json.TryGetValue<TJSONArray>('inputs', Inputs) then
      for Item in Inputs do
        Result.Inputs := Result.Inputs + [Item.Value];
  finally
    Json.Free;
  end;
end;

procedure SaveErrorScript(const AScript: TErrorScript);
var
  Json: TJSONObject;
  Inputs: TJSONArray;
  S: string;
begin
  if AScript.Filename = '' then
  begin
    if FileExists(SettingsFile) then
      TFile.Delete(SettingsFile);
    Exit;
  end;
  Json := TJSONObject.Create;
  try
    Json.AddPair('on_error', AScript.Filename);
    if AScript.Approved <> '' then
      Json.AddPair('approved', AScript.Approved);
    if AScript.RepeatEvery > 0 then
      Json.AddPair('repeat', TJSONNumber.Create(AScript.RepeatEvery));
    Inputs := TJSONArray.Create;
    Json.AddPair('inputs', Inputs);
    for S in AScript.Inputs do
      Inputs.Add(S);
    ForceDirectories(ExtractFilePath(SettingsFile));
    SaveJson(SettingsFile, Json);
  finally
    Json.Free;
  end;
end;

{ What was reported }

function ReportFile(const AScript: string): string;
begin
  Result := RunsFolder + 'schedule ' + GetScheduleKey(AScript) + '.json';
end;

function ReadReport(const AScript: string): TReport;
var
  Json: TJSONValue;
  S: string;
begin
  Result := Default (TReport);
  Json := nil;
  try
    try
      Json := ReadJson(ReportFile(AScript));
      if (Json = nil) or not Json.TryGetValue<string>('message', Result.Message)
        or not Json.TryGetValue<Boolean>('sent', Result.IsSent) or
        not Json.TryGetValue<Boolean>('known', Result.IsKnown) or
        not Json.TryGetValue<string>('started', S) then
        Exit;
      Result.Sent := ISO8601ToDate(S, False);
      Result.Exists := True;
    except
      on E: Exception do; // damaged: the error is reported again
    end;
  finally
    Json.Free;
  end;
end;

procedure SaveReport(const AScript: string; const AReport: TReport);
var
  Json: TJSONObject;
begin
  Json := TJSONObject.Create;
  try
    Json.AddPair('script', AScript);
    Json.AddPair('message', AReport.Message);
    Json.AddPair('sent', TJSONBool.Create(AReport.IsSent));
    Json.AddPair('known', TJSONBool.Create(AReport.IsKnown));
    Json.AddPair('started', DateToISO8601(AReport.Sent, False));
    SaveJson(ReportFile(AScript), Json);
  finally
    Json.Free;
  end;
end;

procedure DeleteReport(const AScript: string);
begin
  if FileExists(ReportFile(AScript)) then
    TFile.Delete(ReportFile(AScript));
end;

// Without the parts which are different in every run: the time, and how many
// entries were tried. A date stays, it can be part of the name of a file
function IsSameError(const A, B: string): Boolean;

  function Prepare(const S: string): string;
  begin
    Result := TRegEx.Replace(RemoveEntryTotals(S),
      '\b\d{1,2}:\d\d(:\d\d([.,]\d+)?)?\b', '');
  end;

begin
  Result := Prepare(A) = Prepare(B);
end;

{ Message }

procedure RunErrorScript(const AErrorScript: TErrorScript;
  const AFolder: string; const AValues: array of string;
  var AResult: TMessageResult);
var
  Json: TJSONObject;
  Input: TInputDescription;
  I: Integer;
  S, Arguments: string;
  Run: TScriptResult;
begin
  AResult.IsOk := False;
  Json := TJSONObject.Create;
  try
    for Input in ReadInputs(AErrorScript.Filename) do
    begin
      I := IndexText(Input.Name, MessageInputs);
      if Input.IsInput and (I >= 0) then
        Json.AddPair(Input.Name, AValues[I]);
    end;
    for S in AErrorScript.Inputs do
      Json.AddPair(S.Substring(0, S.IndexOf('=')),
        S.Substring(S.IndexOf('=') + 1));
    SaveJson(AFolder + MessageInputFile, Json);
  finally
    Json.Free;
  end;
  Arguments := ' /inputs "' + AFolder + MessageInputFile + '"';
  if AErrorScript.Approved <> '' then
    Arguments := Arguments + ' ' + ApprovedParam + ' ' + AErrorScript.Approved;
  Run := RunScript(AErrorScript.Filename, Arguments, AFolder + MessageLog,
    AFolder + MessageResultFile, MessageTimeLimit);
  AResult.IsOk := Run.IsOk;
  AResult.Error := Run.Message;
end;

function ReportResult(const AScript, AFolder, ALog: string; AStarted: TDateTime;
  const AResult: TScriptResult; AErrorScript: TErrorScript): TMessageResult;
const
  Tolerance = 1 / MinsPerDay; // Windows does not start to the second
var
  Report: TReport;
  Text: string;
  IsFirstTry, HasScript: Boolean;
begin
  Result := Default (TMessageResult);
  Report := ReadReport(AScript);
  try
    if AErrorScript.Filename = '' then
      AErrorScript := LoadErrorScript;
  except
    on E: Exception do
      Result.Error := E.Message; // damaged settings
  end;
  HasScript := (AErrorScript.Filename <> '') or (Result.Error <> '');

  if AResult.IsOk then
  begin
    if not Report.Exists then
      Exit;
    if not Report.IsKnown then
    begin
      DeleteReport(AScript);
      Exit;
    end;
    Result.State := StateRecovered;
    Text := Report.Message;
  end
  else
  begin
    Text := AResult.Message;
    Result.State := StateFailed;
    if Report.Exists and Report.IsSent and IsSameError(Report.Message, Text)
    then
    begin
      if (AErrorScript.RepeatEvery = 0) or
        (AStarted < Report.Sent + AErrorScript.RepeatEvery / MinsPerDay -
        Tolerance) then
        Exit(Default (TMessageResult));
      Result.State := StateRepeated;
    end;
  end;

  try
    if not HasScript then
    begin
      ShowNotification(Format(IfThen(AResult.IsOk, stdNotifyRecovered,
        stdNotifyFailed), [ExtractFileName(AScript)]), Text, ALog);
      Result.IsOk := True;
    end
    else if Result.Error = '' then
      RunErrorScript(AErrorScript, AFolder, [AScript, Result.State, Text,
        IntToStr(AResult.Line), AResult.Command, ALog,
        GetEnvironmentVariable('COMPUTERNAME'),
        FormatDateTime('yyyy"-"mm"-"dd hh":"nn":"ss', AStarted)], Result);
  except
    on E: Exception do
      Result.Error := E.Message;
  end;

  if AResult.IsOk then
  begin
    // otherwise the next successful run tries it again
    if Result.IsOk then
      DeleteReport(AScript);
    Exit;
  end;
  IsFirstTry := not Report.Exists or Report.IsSent or
    not IsSameError(Report.Message, Text);
  Report.Message := Text;
  Report.IsSent := Result.IsOk;
  Report.Sent := AStarted;
  Report.IsKnown := Report.IsKnown or Result.IsOk;
  // better than nothing, but only once
  if not Result.IsOk and HasScript and IsFirstTry then
    try
      ShowNotification(Format(stdNotifyFailed, [ExtractFileName(AScript)]),
        Format(stdNotifyNoMessage, [Result.Error]) + sLineBreak + Text, ALog);
      Report.IsKnown := True;
    except
      on E: Exception do; // the first error is more important
    end;
  SaveReport(AScript, Report);
end;

end.
