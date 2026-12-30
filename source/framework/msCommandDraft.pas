(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Creates a *.commands file for the commands of a plugin with a DLL. The names and
the default values of the parameters come from a new command. What they mean and
which values are possible is only known to the developer of the plugin.
-----------------------------------------------------------------------------*)

unit msCommandDraft;

interface

uses
  System.Classes;

// APlugin: file, or its name without a folder. Commands with a description are
// left out. ATarget: empty = in the current folder. Returns its full path
function SaveCommandDraft(const APlugin, ATarget: string;
  out ACommands: TArray<string>): string;

implementation

uses
  System.SysUtils, System.StrUtils, System.Character, msGlobals, msProgram,
  msPluginHandler, msScriptFormat;

resourcestring
  stdDraftNoPlugin = 'The plugin "%s" is not loaded. It must be in a ' +
    'subfolder of "plugins". Loaded plugins: %s';
  stdDraftExists = 'The file "%s" already exists';
  stdDraftNothing = 'All commands of the plugin "%s" already have a ' +
    'description';
  stdDraftFailed = 'The command %s cannot be created: %s';

const
  Extension = '.commands';
  Header = '; Commands of %s for scripts (*.ms), read by Make Studio if this'#13#10 +
    '; file is next to the plugin. Draft: check it and add the explanations.'#13#10 +
    '; "%s" describes the format.'#13#10 +
    ';'#13#10 +
    ';   short-name=Parameter of the plugin, type, default=value'#13#10 +
    ';'#13#10 +
    '; main= is the value behind the name of the command. Types: text, path, int,'#13#10 +
    '; bool(value of the plugin for false|value for true),'#13#10 +
    '; enum(name=value|name=value). A list which the plugin saves as Count,'#13#10 +
    '; Param1, Param2...: files=Count/Param#, texts or paths'#13#10;
  Guide = 'doc/plugins.md';
  // have a meaning of their own in the file or in a script
  UsedNames: array [0 .. 11] of string = ('type', 'main', 'fixed', 'hidden',
    'help', 'example', 'result', 'results', 'caption', 'on-error',
    'warnings', 'end');

type
  TDraftParam = record
    Original, ShortName, Value: string;
  end;

// "OutputDir" -> "output-dir", "HTMLFile" -> "html-file"
function MakeShortName(const AName: string): string;
var
  I: Integer;
begin
  Result := '';
  for I := 1 to Length(AName) do
    if not CharInSet(AName[I], ['a' .. 'z', 'A' .. 'Z', '0' .. '9']) then
      Result := Result + '-'
    else
    begin
      if AName[I].IsUpper and (I > 1) and (AName[I - 1].IsLower or
        (I < Length(AName)) and AName[I - 1].IsUpper and AName[I + 1].IsLower)
      then
        Result := Result + '-';
      Result := Result + AName[I].ToLower;
    end;
  while Result.Contains('--') do
    Result := Result.Replace('--', '-');
  Result := Result.Trim(['-']);
  if (Result = '') or CharInSet(Result[1], ['0' .. '9']) or
    MatchStr(Result, UsedNames) then
    Result := ('value-' + Result).TrimRight(['-']);
end;

function IsNumber(const AText: string): Boolean;
var
  Value: Integer;
begin
  Result := TryStrToInt(AText, Value) and (IntToStr(Value) = AText);
end;

function IsBool(const AText: string): Boolean;
begin
  Result := MatchText(AText, ['True', 'False']);
end;

function IsOneLine(const AText: string): Boolean;
begin
  Result := AText.IndexOfAny([#10, #13]) < 0;
end;

function ReadParams(ACommand: TCommand): TArray<TDraftParam>;
var
  P, Other: TDraftParam;
  N: Integer;
  Name, S: string;
  IsUsed: Boolean;
begin
  Result := nil;
  for S in ACommand.GetParamNames do
  begin
    P.Original := S;
    if P.Original = '' then
      Continue;
    P.Value := ACommand.GetParam(P.Original);
    Name := MakeShortName(P.Original);
    P.ShortName := Name;
    N := 1;
    repeat
      IsUsed := False;
      for Other in Result do
        IsUsed := IsUsed or (Other.ShortName = P.ShortName);
      if IsUsed then
      begin
        Inc(N);
        P.ShortName := Name + '-' + IntToStr(N);
      end;
    until not IsUsed;
    Result := Result + [P];
  end;
end;

// The first text is probably the most important value
function FindMain(const AParams: TArray<TDraftParam>): Integer;
begin
  for Result := 0 to High(AParams) do
    if not IsNumber(AParams[Result].Value) and not IsBool(AParams[Result].Value)
    then
      Exit;
  Result := -1;
end;

// Relative paths start at the folder of the script
function TextKind(const AName: string): string;
const
  Paths: array [0 .. 5] of string = ('file', 'filename', 'dir', 'directory',
    'folder', 'path');
var
  Ending: string;
begin
  Result := 'text';
  for Ending in Paths do
    if EndsText(Ending, AName) then
      Result := 'path';
end;

// "SourceCount" with the value 0: Source1, Source2... are missing in a new
// command, only the developer knows them
function IsListCount(const AParam: TDraftParam): Boolean;
begin
  Result := EndsText('Count', AParam.Original) and (AParam.Value = '0') and
    (Length(AParam.Original) > Length('Count'));
end;

function ListLine(const AParam: TDraftParam): string;
var
  Name: string;
begin
  Name := Copy(AParam.Original, 1, Length(AParam.Original) - Length('Count'));
  Result := Format(';%s=%s/%s#, texts', [MakeShortName(Name), AParam.Original,
    Name]);
end;

function ParamLine(const AParam: TDraftParam; AIsMain: Boolean): string;
begin
  Result := AParam.Original + ', ';
  if AIsMain then
    Exit('main=' + Result + TextKind(AParam.Original));
  Result := AParam.ShortName + '=' + Result;
  if IsBool(AParam.Value) then
  begin
    // exactly as the plugin writes it
    if AParam.Value = LowerCase(AParam.Value) then
      Result := Result + 'bool(false|true)'
    else
      Result := Result + 'bool(False|True)';
  end
  else if IsNumber(AParam.Value) then
    Result := Result + 'int'
  else
    Result := Result + TextKind(AParam.Original);
  // it is not needed in a script which does not change it
  if IsOneLine(AParam.Value) then
    Result := Result + ', default=' + AParam.Value;
end;

// Many commands show a value in their caption, it is not saved then
function HasFixedCaption(ACommand: TCommand;
  const AParams: TArray<TDraftParam>): Boolean;
const
  Probe = 'makestudio-draft';
var
  P: TDraftParam;
begin
  Result := not ContainsText(ACommand.Caption, Probe);
  for P in AParams do
    if Result and not IsNumber(P.Value) and not IsBool(P.Value) then
      try
        ACommand.SetParam(P.Original, Probe);
        Result := not ContainsText(ACommand.Caption, Probe);
        ACommand.SetParam(P.Original, P.Value);
      except
        on Exception do
          ; // the parameter does not accept every text
      end;
end;

procedure AddCommand(ALines: TStrings; AType: TCommandTypeItem;
  const AName: string);
var
  Command: TCommand;
  Params: TArray<TDraftParam>;
  Caption: string;
  I, Main: Integer;
begin
  Command := TCommand.Create(AType, Programhandler);
  try
    Params := ReadParams(Command);
    Main := FindMain(Params);
    Caption := Command.Caption;
    ALines.Add('');
    ALines.Add('[' + AName + ']');
    ALines.Add('type=' + AType.Identifier);
    if HasFixedCaption(Command, Params) and (Caption <> '') and
      IsOneLine(Caption) and not Caption.Contains('|') then
      ALines.Add('caption=' + Caption);
    for I := 0 to High(Params) do
      if IsListCount(Params[I]) then
      begin
        ALines.Add('; Probably a list. Save a program with this command and ' +
          'compare the names');
        ALines.Add(ListLine(Params[I]));
      end
      else
        ALines.Add(ParamLine(Params[I], I = Main));
    ALines.Add(';help=What the command does');
    for I := 0 to High(Params) do
      if I = Main then
        ALines.Add(';help.main=What the value means')
      else if not IsListCount(Params[I]) then
        ALines.Add(';help.' + Params[I].ShortName + '=What the value means');
    ALines.Add(';result=What "result:" returns. Remove the line if there is ' +
      'no result');
    ALines.Add(';example=' + AName + IfThen(Main >= 0, ' "value"'));
  finally
    Command.Free;
  end;
end;

function FindPlugin(const AName: string): TMakeStudioPlugin;
var
  I: Integer;
  Names: TArray<string>;
  Name: string;
begin
  Names := nil;
  for I := 0 to PluginHandler.Plugins.Count - 1 do
  begin
    Result := PluginHandler.Plugins[I];
    Name := ExtractFileName(Result.Filename);
    if SameText(Name, ExtractFileName(AName)) or
      SameText(ChangeFileExt(Name, ''), ExtractFileName(AName)) then
      Exit;
    Names := Names + [Name];
  end;
  raise Exception.CreateFmt(stdDraftNoPlugin, [AName, string.Join(', ',
    Names)]);
end;

function IsDescribed(const AIdentifier: string): Boolean;
var
  D: TCommandDescription;
begin
  Result := False;
  for D in ScriptDescriptions do
    Result := Result or SameText(D.Identifier, AIdentifier);
end;

function SaveCommandDraft(const APlugin, ATarget: string;
  out ACommands: TArray<string>): string;
var
  Plugin: TMakeStudioPlugin;
  Lines: TStringList;
  Check: TCommandDescriptions;
  CommandType: TCommandTypeItem;
  Name, Error: string;
  I: Integer;
begin
  ACommands := nil;
  Error := '';
  Plugin := FindPlugin(APlugin);
  Result := ATarget;
  if Result = '' then
    Result := ChangeFileExt(ExtractFileName(Plugin.Filename), Extension);
  Result := ExpandFileName(Result);
  if FileExists(Result) then
    raise Exception.CreateFmt(stdDraftExists, [Result]);

  Lines := TStringList.Create;
  Check := TCommandDescriptions.Create;
  try
    Lines.Text := Format(Header, [ExtractFileName(Plugin.Filename), Guide]);
    for I := Plugin.FirstCommand to Plugin.FirstCommand +
      Plugin.CommandCount - 1 do
    begin
      CommandType := CommandTypes[I];
      Name := LowerCase(CommandType.Identifier);
      if IsDescribed(CommandType.Identifier) or MatchStr(Name, ACommands) then
        Continue;
      try
        AddCommand(Lines, CommandType, Name);
        ACommands := ACommands + [Name];
      except
        on E: Exception do
        begin
          // the others are still of use
          Error := Format(stdDraftFailed, [Name, E.Message.Replace(#13, ' ')
            .Replace(#10, ' ')]);
          Lines.Add('');
          Lines.Add('; ' + Error);
        end;
      end;
    end;
    if (ACommands = nil) and (Error <> '') then
      raise Exception.Create(Error);
    if ACommands = nil then
      raise Exception.CreateFmt(stdDraftNothing,
        [ExtractFileName(Plugin.Filename)]);
    // Make Studio must be able to read it
    Check.LoadFromStrings(Lines, ExtractFileName(Result));
    Lines.WriteBOM := False;
    Lines.SaveToFile(Result, TEncoding.UTF8);
  finally
    Check.Free;
    Lines.Free;
  end;
end;

end.
