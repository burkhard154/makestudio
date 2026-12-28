(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Command line "ms /ai": sets up the AI services of the user
-----------------------------------------------------------------------------*)

unit msAiConsole;

interface

// Evaluates the parameters. Returns the exit code
function RunAiCommand: Integer;

implementation

uses
  System.SysUtils, JclAnsiStrings, msSecrets, msSecretConsole, msAiServices,
  msAiCommands;

resourcestring
  stdAiParameters = 'Parameters:' + sLineBreak +
    'ms /ai add claude [/model <name>]' + sLineBreak +
    'ms /ai add openai /model <name>' + sLineBreak +
    'ms /ai add <name> <address> /model <name> [/key] [/claude]' + sLineBreak +
    '   for example: ms /ai add local http://localhost:11434/v1 /model <name>' +
    sLineBreak +
    '   /key       asks for a key, always done for https:// addresses' +
    sLineBreak +
    '   /claude    the service has the interface of Claude' + sLineBreak +
    'ms /ai list' + sLineBreak +
    'ms /ai test [<name>]       sends a short request' + sLineBreak +
    'ms /ai default <name>      is used by scripts which do not name a service' +
    sLineBreak +
    'ms /ai remove <name>' + sLineBreak +
    'ms /ai limit [<number>]    requests of one run' + sLineBreak +
    'Never write the key on the command line, "add" asks for it';
  stdAiEnterKey = 'Key for "%s": ';
  stdAiEnterKeyOptional = 'Key for "%s" (empty: none): ';
  stdAiAdded = 'The AI service "%s" is set up: %s, model %s';
  stdAiIsDefault = 'It is the default of this computer';
  stdAiSendsTo = 'The commands ai.ask and ai.extract send their task and text ' +
    'to this address. How long they are kept there depends on the provider ' +
    'and your contract.';
  stdAiRetention = 'The model %s requires that the provider keeps them for ' +
    '30 days.';
  stdAiRemoved = 'The AI service "%s" and its key are removed';
  stdAiNewDefault = 'There is no default any more, choose one with ' +
    '"ms /ai default <name>"';
  stdAiDefault = 'The default is "%s"';
  stdAiNone = 'No AI service is set up. Nothing is sent to an AI.';
  stdAiLimit = 'Limit: %d requests per run';
  stdAiTested = 'The service works. Model: %s';
  stdAiMarkDefault = '  (default)';
  stdAiMarkEnvironment = '  (environment variables)';
  stdAiMarkNoKey = '  (key is missing)';

procedure Print(const AText: string);
begin
  Writeln(StrAnsiToOem(AnsiString(AText)));
end;

procedure PrintParameters;
begin
  Print(stdAiParameters);
end;

// False: wrong parameters
function Add: Boolean;
var
  Service: TAiService;
  I: Integer;
  S, Key: string;
  AskKey, IsClaude, IsOptional: Boolean;
  Settings: TAiSettings;
begin
  Service := Default (TAiService);
  Service.Name := ParamStr(3);
  AskKey := False;
  IsClaude := SameText(Service.Name, ClaudeName);
  I := 4;
  while I <= ParamCount do
  begin
    S := ParamStr(I);
    if SameText(S, '/model') and (I < ParamCount) and (Service.Model = '') then
    begin
      Inc(I);
      Service.Model := ParamStr(I);
    end
    else if SameText(S, '/key') then
      AskKey := True
    else if SameText(S, '/claude') then
      IsClaude := True
    else if S.StartsWith('/') or (Service.Address <> '') then
      Exit(False)
    else
      Service.Address := S;
    Inc(I);
  end;
  if (Service.Name = '') or Service.Name.StartsWith('/') then
    Exit(False);
  if not IsClaude then
    Service.Kind := akOpenAI;
  CheckAiService(Service);

  IsOptional := (Service.Kind <> akClaude) and not AskKey;
  Key := '';
  if not IsOptional or Service.Address.StartsWith('https:', True) then
  begin
    if IsOptional then
      S := stdAiEnterKeyOptional
    else
      S := stdAiEnterKey;
    Key := Trim(ReadPassword(Format(S, [Service.Name])));
    CheckAiKey(Key);
    if (Key = '') and not IsOptional then
      raise Exception.Create(stdErrSecretEmpty);
  end;
  Service.HasKey := Key <> '';
  SaveAiService(Service, Key);

  Print(Format(stdAiAdded, [Service.Name, Service.Address, Service.Model]));
  Settings := LoadAiSettings;
  if SameText(Settings.Default, Service.Name) then
    Print(stdAiIsDefault);
  Print(stdAiSendsTo);
  if (Service.Kind = akClaude) and SameText(Service.Model, ClaudeModel) then
    Print(Format(stdAiRetention, [Service.Model]));
  Result := True;
end;

procedure List;
var
  Settings: TAiSettings;
  S: TAiService;
  Line: string;
begin
  Settings := LoadAiSettings;
  if Settings.Services = nil then
    Print(stdAiNone);
  for S in Settings.Services do
  begin
    Line := S.Name + ': ' + S.Address + ', ' + S.Model;
    if SameText(S.Name, Settings.Default) then
      Line := Line + stdAiMarkDefault;
    if S.IsFromEnvironment then
      Line := Line + stdAiMarkEnvironment;
    if S.HasKey and not IsSecretStored(AiKeyName(S.Name)) then
      Line := Line + stdAiMarkNoKey;
    Print(Line);
  end;
  Print(Format(stdAiLimit, [Settings.Limit]));
end;

function RunAiCommand: Integer;
var
  Command, Name: string;
  Limit: Integer;
begin
  Result := 0;
  Command := ParamStr(2);
  Name := ParamStr(3);
  if SameText(Command, 'add') and (ParamCount >= 3) then
  begin
    if not Add then
    begin
      PrintParameters;
      Result := 1;
    end;
  end
  else if SameText(Command, 'list') and (ParamCount = 2) then
    List
  else if SameText(Command, 'test') and (ParamCount <= 3) then
    Print(Format(stdAiTested, [TestAiService(Name, nil,
      procedure(AText: string)
      begin
        Print(AText);
      end)]))
  else if SameText(Command, 'default') and (ParamCount = 3) then
  begin
    SetDefaultAiService(Name);
    Print(Format(stdAiDefault, [LoadAiSettings.Default]));
  end
  else if SameText(Command, 'remove') and (ParamCount = 3) then
  begin
    if not RemoveAiService(Name) then
      raise EAiError.CreateFmt(stdErrAiUnknown, [Name]);
    Print(Format(stdAiRemoved, [Name]));
    with LoadAiSettings do
      if (Default = '') and (Services <> nil) then
        Print(stdAiNewDefault);
  end
  else if SameText(Command, 'limit') and (ParamCount <= 3) then
  begin
    if ParamCount = 3 then
    begin
      if not TryStrToInt(Name, Limit) then
        Limit := 0;
      SetAiLimit(Limit);
    end;
    Print(Format(stdAiLimit, [LoadAiSettings.Limit]));
  end
  else
  begin
    PrintParameters;
    Result := 1;
  end;
end;

end.
