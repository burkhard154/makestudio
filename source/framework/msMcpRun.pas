(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Runs one script for the MCP server, in its own process and after the approval.
Everything is exchanged in a folder: request.json is read, waiting exists while
the window is open, log.txt grows, result.json is written at the end.
-----------------------------------------------------------------------------*)

unit msMcpRun;

interface

const
  RunRequestFile = 'request.json';
  RunWaitingFile = 'waiting';
  RunLogFile = 'log.txt';
  RunResultFile = 'result.json';

procedure RunMcpScript(const AFolder: string);

implementation

uses
  System.SysUtils, System.Classes, System.JSON, System.IOUtils, System.StrUtils,
  System.Variants, Winapi.Windows, Vcl.Forms, Vcl.ExtCtrls, makestudio_TLB, msGlobals, msUtils,
  msProgram, msScriptFormat, msInputs, msSecrets, msDescribe, msApproval,
  msApproveRun, msAiServices, msLanguage,
  msLanguageSettings;

resourcestring
  stdRunNoDesktop = 'The script was not started: there is no desktop where ' +
    'the user could allow it';
  stdRunNotAllowed = 'The script was not started: the user did not allow it';
  stdRunTimeout = 'The script was not started: the user did not answer';
  stdRunStopped = 'The script was stopped';
  stdRunInputs = 'Inputs:';
  stdRunSecrets = 'Reads these passwords: ';
  stdRunAiService = 'Sends texts to the AI service ';
  stdRunDefault = '(default)';
  stdRunInputUnknown = 'Unknown input "%s"';
  stdRunInputMissing = 'The input "%s" is missing';
  stdRunSecretMissing = 'The password "%s" is not stored. The user can store ' +
    'it with "ms /secret set" or in the editor with Extra / Passwords';

type
  // Commands which wait process messages, so the timer can stop them
  TStopper = class
  private
    FEvent: THandle;
    FTimer: TTimer;
    procedure TimerTimer(Sender: TObject);
  public
    constructor Create(const AEvent: string);
    destructor Destroy; override;
    function IsStopped: Boolean;
  end;

var
  LogFile: TFileStream;
  LogLines: TStringList;

{ Log }

procedure AddLogLine(S: string);
var
  Bytes: TBytes;
begin
  S := MaskSecrets(S);
  LogLines.Add(S);
  Bytes := TEncoding.UTF8.GetBytes(S + sLineBreak);
  LogFile.WriteBuffer(Bytes, Length(Bytes));
end;

procedure AddLogLines(sl: TStringList);
var
  S: string;
begin
  for S in sl do
    AddLogLine(S);
end;

procedure ClearLog;
begin
  // the AI tool reads the file, so only the text for "save-log" is cleared
  LogLines.Clear;
end;

procedure SaveLog(Filename: string);
begin
  try
    LogLines.SaveToFile(Filename);
  except
    on E: Exception do
      AddLogLine(E.Message);
  end;
end;

procedure SaveLogAuto;
begin
  // is in the folder of the run
end;

{ TStopper }

constructor TStopper.Create(const AEvent: string);
begin
  inherited Create;
  FEvent := OpenEvent(SYNCHRONIZE, False, PChar(AEvent));
  Win32Check(FEvent <> 0);
  FTimer := TTimer.Create(nil);
  FTimer.Interval := 200;
  FTimer.OnTimer := TimerTimer;
end;

destructor TStopper.Destroy;
begin
  FTimer.Free;
  if FEvent <> 0 then
    CloseHandle(FEvent);
  inherited;
end;

function TStopper.IsStopped: Boolean;
begin
  Result := WaitForSingleObject(FEvent, 0) = WAIT_OBJECT_0;
end;

procedure TStopper.TimerTimer(Sender: TObject);
begin
  if IsStopped and Programhandler.IsRun then
    Programhandler.ActiveProgram.Canceled := True;
end;

{ Run }

function IndentText(const S: string): string;
begin
  // a value cannot look like a line of the window
  Result := S.Replace(#13#10, #10).Replace(#13, #10)
    .Replace(#10, sLineBreak + '    | ');
end;

// Checks everything which would fail anyway, so the user is not asked in vain
function CheckValues(const AFilename: string; AFiles: TScriptFiles;
  AValues: TStrings): string;
var
  Inputs: TArray<TInputDescription>;
  D: TInputDescription;
  Name, Dir, Text: string;
  Service: TAiService;
  I: Integer;
  IsKnown: Boolean;
begin
  Inputs := ReadInputs(AFilename);
  Dir := ExtractFileDir(AFilename);
  for I := 0 to AValues.Count - 1 do
  begin
    IsKnown := False;
    for D in Inputs do
      IsKnown := IsKnown or D.IsInput and SameText(D.Name, AValues.Names[I]);
    if not IsKnown then
      raise Exception.CreateFmt(stdRunInputUnknown, [AValues.Names[I]]);
  end;

  Text := '';
  for D in Inputs do
  begin
    if D.IsSecret and not D.Optional and not IsSecretStored(D.StoredName) then
      raise Exception.CreateFmt(stdRunSecretMissing, [D.StoredName]);
    if not D.IsInput then
      Continue;
    I := AValues.IndexOfName(D.Name);
    if I >= 0 then
      Text := Text + '  ' + D.Name + ' = ' +
        IndentText(VarToStr(ConvertInput(D, AValues.ValueFromIndex[I], Dir))) +
        sLineBreak
    else if D.HasDefault then
      Text := Text + '  ' + D.Name + ' = ' + IndentText(D.Default) + ' ' +
        stdRunDefault + sLineBreak
    else
      raise Exception.CreateFmt(stdRunInputMissing, [D.Name]);
  end;
  if Text <> '' then
    Text := stdRunInputs + sLineBreak + Text;

  Name := string.Join(', ', AFiles.Secrets);
  if Name <> '' then
    Text := Text + stdRunSecrets + Name + sLineBreak;
  for Name in AFiles.AiServices do
    if Name.Contains('%') then
      Text := Text + stdRunAiService + Name + sLineBreak
    else
    begin
      Service := GetAiService(Name); // fails if it is not set up
      Text := Text + stdRunAiService + Service.Name + ' (' + Service.Address +
        ')' + sLineBreak;
    end;
  Result := Text;
end;

// The text of "description"
function GetDescription(const AFilename: string): string;
var
  Json: TJSONValue;
begin
  Result := '';
  Json := TJSONObject.ParseJSONValue(DescribeScript(AFilename));
  try
    if (Json <> nil) and Json.TryGetValue<string>('description', Result) and
      (Result <> '') then
      Result := IndentText(Result) + sLineBreak + sLineBreak;
  finally
    Json.Free;
  end;
end;

function AskUser(AFiles: TScriptFiles; const AFilename, AFolder: string;
  AStopper: TStopper): string;
var
  Answer: TApproval;
begin
  if not HasDesktop then
    Exit(stdRunNoDesktop);
  TFile.WriteAllText(AFolder + RunWaitingFile, '');
  try
    // only the window is translated, the texts of the script are not
    StartUserLanguage;
    try
      Answer := DlgApproveRun(AFiles, GetDescription(AFilename) +
        CheckValues(AFilename, AFiles, Programhandler.InputValues),
        AStopper.IsStopped);
    finally
      StopTranslation;
    end;
    case Answer of
      apOnce:
        Result := '';
      apAlways:
        begin
          AllowAlways(AFiles);
          Result := '';
        end;
      apTimeout:
        Result := stdRunTimeout;
      apStopped:
        Result := stdRunStopped;
    else
      Result := stdRunNotAllowed;
    end;
  finally
    System.SysUtils.DeleteFile(AFolder + RunWaitingFile);
  end;
end;

procedure SaveRunResult(const AFolder, ARun: string; AIsStarted: Boolean);
var
  Root: TJSONObject;
begin
  Root := TJSONObject.ParseJSONValue(ARun) as TJSONObject;
  try
    Root.AddPair('started', TJSONBool.Create(AIsStarted));
    SaveScriptText(Root.ToJSON, AFolder + RunResultFile + '.new');
    // the server never sees half of a file
    RenameFile(AFolder + RunResultFile + '.new', AFolder + RunResultFile);
  finally
    Root.Free;
  end;
end;

procedure RunMcpScript(const AFolder: string);
var
  Folder, Filename, Error, Text: string;
  Request: TJSONObject;
  Pair: TJSONPair;
  Files: TScriptFiles;
  Stopper: TStopper;
  IsOk, IsStarted: Boolean;
begin
  Folder := IncludeTrailingPathDelimiter(AFolder);
  Request := TJSONObject.ParseJSONValue(TFile.ReadAllText(Folder +
    RunRequestFile, TEncoding.UTF8)) as TJSONObject;
  // contains the values of the inputs
  System.SysUtils.DeleteFile(Folder + RunRequestFile);
  LogLines := TStringList.Create;
  LogFile := TFileStream.Create(Folder + RunLogFile, fmCreate or
    fmShareDenyWrite);
  _AddLog := AddLogLine;
  _AddLogStrings := AddLogLines;
  _ClearLog := ClearLog;
  _SaveLog := SaveLog;
  _SaveLogAuto := SaveLogAuto;
  ProgramAddLog := AddLogLine;
  ProgramClearLog := ClearLog;

  Files := nil;
  IsStarted := False;
  Error := '';
  InitGlobals(mkCommandLine);
  Stopper := TStopper.Create(Request.GetValue<string>('stop'));
  Application.Title := 'Make Studio';
  InitializeApplication;
  // the list of all plugins helps nobody here
  LogFile.Size := 0;
  LogLines.Clear;
  try
    Filename := Request.GetValue<string>('path');
    // from here on, the files cannot be changed any more
    Files := TScriptFiles.Create(Filename);
    SetApprovedFiles(Files);
    for Pair in Request.GetValue<TJSONObject>('inputs') do
      Programhandler.InputValues.Add(Pair.JsonString.Value + '=' +
        Pair.JsonValue.Value);
    Programhandler.InputDir := ExtractFileDir(Filename);
    IsOk := Programhandler.LoadFromFile(Filename) and
      Programhandler.CheckSyntax;
    if IsOk then
    begin
      // its messages are for the AI and stay English
      CheckValues(Filename, Files, Programhandler.InputValues);
      if not IsAlwaysAllowed(Files) then
        Error := AskUser(Files, Filename, Folder, Stopper)
      else if Stopper.IsStopped then
        Error := stdRunStopped;
      if Error = '' then
      begin
        IsStarted := True;
        IsOk := Programhandler.Execute;
        if not IsOk and Stopper.IsStopped then
          Error := stdRunStopped;
      end;
    end;
  except
    on E: Exception do
      Error := E.Message;
  end;
  LogFile.Free;
  if Error <> '' then
    Text := DescribeRun(nil, False, Error)
  else
    Text := DescribeRun(Programhandler, IsOk);
  SaveRunResult(Folder, Text, IsStarted);
  // without unloading: a plugin could wait or show a message there. Programs
  // which the script has left in the background go on
  TerminateProcess(GetCurrentProcess, 0);
end;

end.
