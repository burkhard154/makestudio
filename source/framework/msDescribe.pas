(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Information for other programs as JSON: inputs, results and passwords of a
script, and the result of a run. See doc/script-format.md.
-----------------------------------------------------------------------------*)

unit msDescribe;

interface

uses
  System.SysUtils, msProgram, msInputs;

// Checked inputs, results and secrets of a file, without extensions
function ReadInputs(const AFilename: string): TArray<TInputDescription>;
// The same as JSON
function DescribeScript(const AFilename: string): string;
// Result of the last run, AError is used if the program was not started at all
// Errors and warnings of the last run as text, one per line. '' = none
function DescribeMessages: string;
function DescribeRun(AProgram: TProgram; ASuccess: Boolean;
  const AError: string = ''): string;
// The same for a program which was only checked, with files which are missing
function DescribeCheck(AProgram: TProgram; const AFilename: string;
  ASuccess: Boolean): string;
// "file(line): message" for the last error of the program
function DescribeError(AProgram: TProgram): string;

type
  TMissingFile = record
    Line: Integer;
    Filename: string;
  end;

// Files which are started by the script and do not exist
function FindMissingFiles(const AFilename: string): TArray<TMissingFile>;

implementation

uses
  System.Classes, System.JSON, System.Variants, System.StrUtils, msErrorHandling, msScriptFormat, msSecrets,
  msGlobals, msJson, msMessages;

resourcestring
  stdMessageError = 'Error: %s';
  stdMessageWarning = 'Warning: %s';
  stdMessageHint = 'Hint: %s';
  stdMessageMore = '%d more message(s)';
  stdRunCanceled = 'The program was canceled';
  stdFileMissing = 'The file "%s" does not exist';

// Only ASCII characters, so the code page of the reader does not matter
function JsonText(AObject: TJSONObject): string;
var
  C: Char;
  Output: TStringBuilder;
begin
  Output := TStringBuilder.Create;
  try
    for C in AObject.Format(2) do
      if Ord(C) > 126 then
        Output.Append('\u' + IntToHex(Ord(C), 4))
      else
        Output.Append(C);
    Result := Output.ToString;
  finally
    Output.Free;
  end;
end;

function JsonValue(const AValue: Variant): TJSONValue;
begin
  if VarType(AValue) = varBoolean then
    Result := TJSONBool.Create(AValue)
  else if VarIsOrdinal(AValue) then
    Result := TJSONNumber.Create(Int64(AValue))
  else
    Result := TJSONString.Create(VarToStr(AValue));
end;

// Objects and lists from JSON are written as they are, not as text
function ItemValue(const AItem: TJsonItem): TJSONValue;
var
  Number: Double;
begin
  Result := nil;
  if VarIsStr(AItem.Value) then
    if AItem.IsNumber and TryJsonNumber(AItem.Value, Number) then
      Result := TJSONNumber.Create(string(AItem.Value))
    else
      Result := ParseJson(AItem.Value);
  if Result = nil then
    Result := JsonValue(AItem.Value);
end;

// Text of the command "description"
function ReadText(const AFilename: string): string;
var
  Script: TScriptProgram;
  Command: TScriptCommand;
begin
  Result := '';
  Script := TScriptProgram.Create;
  try
    LoadScriptFile(Script, AFilename);
    for Command in Script do
      if SameText(Command.Identifier, IdDescription) and
        not Command.Disabled and (Result = '') then
        Command.FindParam('Value', Result);
  finally
    Script.Free;
  end;
end;

function FileItems(AScript: TScriptProgram): TArray<TProgramItem>;

  function GetItem(ACommand: TScriptCommand): TProgramItem;
  begin
    Result.Identifier := ACommand.Identifier;
    Result.Disabled := ACommand.Disabled;
    Result.GetParam := function(AName: string): string
      begin
        ACommand.FindParam(AName, Result);
      end;
  end;

var
  Command: TScriptCommand;
begin
  Result := nil;
  for Command in AScript do
    Result := Result + [GetItem(Command)];
end;

function ReadInputs(const AFilename: string): TArray<TInputDescription>;
var
  Script: TScriptProgram;
begin
  Script := TScriptProgram.Create;
  try
    LoadScriptFile(Script, AFilename);
    try
      Result := CollectInputs(FileItems(Script));
    except
      on E: EInputError do
        raise EScriptError.CreateLine(Script[E.Index].Line, E.Message);
    end;
  finally
    Script.Free;
  end;
end;

function DescribeScript(const AFilename: string): string;
var
  Descriptions: TArray<TInputDescription>;
  Root, Item: TJSONObject;
  Inputs, Results, Secrets, Values: TJSONArray;
  D: TInputDescription;
  S: string;
begin
  Descriptions := ReadInputs(AFilename);
  S := ReadText(AFilename);
  Root := TJSONObject.Create;
  try
    Root.AddPair('file', ExpandFileName(AFilename));
    if S <> '' then
      Root.AddPair('description', S);
    Inputs := TJSONArray.Create;
    Root.AddPair('inputs', Inputs);
    Results := TJSONArray.Create;
    Root.AddPair('results', Results);
    Secrets := TJSONArray.Create;
    Root.AddPair('secrets', Secrets);
    for D in Descriptions do
    begin
      Item := TJSONObject.Create;
      if D.IsResult then
        Results.AddElement(Item)
      else if D.IsSecret then
        Secrets.AddElement(Item)
      else
        Inputs.AddElement(Item);
      Item.AddPair('name', D.Name);
      if D.IsSecret then
      begin
        if D.StoredName <> '' then
          Item.AddPair('from', D.StoredName);
        Item.AddPair('required', TJSONBool.Create(not D.Optional));
        Item.AddPair('stored', TJSONBool.Create((D.StoredName <> '') and
          IsSecretStored(D.StoredName)));
        if D.UserVariable <> '' then
          Item.AddPair('user', D.UserVariable);
      end;
      if D.IsInput then
      begin
        Item.AddPair('type', D.DataType);
        Item.AddPair('required', TJSONBool.Create(not D.HasDefault));
        if D.HasDefault then
          // paths stay relative to the script, variables are not replaced
          if D.Default.Contains('%') then
            Item.AddPair('default', D.Default)
          else
            Item.AddPair('default', JsonValue(ConvertInput(D,
              D.Default, '')));
        if D.Values <> nil then
        begin
          Values := TJSONArray.Create;
          Item.AddPair('values', Values);
          for S in D.Values do
            Values.Add(S);
        end;
      end;
      if D.Description <> '' then
        Item.AddPair('description', D.Description);
    end;
    Result := JsonText(Root);
  finally
    Root.Free;
  end;
end;

// The program only knows the number of the command, the file has more lines
procedure FindPosition(const AError: TProgramError; out ALine: Integer; out ACommand: string);
var
  Script: TScriptProgram;
begin
  ACommand := '';
  ALine := AError.FileLine;
  if (ALine > 0) or (AError.Line <= 0) or not ScriptExists(AError.Filename) then
    Exit;
  Script := TScriptProgram.Create;
  try
    try
      LoadScriptFile(Script, AError.Filename);
      if AError.Line <= Script.Count then
      begin
        ALine := Script[AError.Line - 1].Line;
        ACommand := ShortCommandName(Script,
          Script[AError.Line - 1]);
      end;
    except
      on Exception do
        ; // changed since the start: the position is not known
    end;
  finally
    Script.Free;
  end;
end;

function FindMissingFiles(const AFilename: string): TArray<TMissingFile>;
var
  Script: TScriptProgram;
  Command: TScriptCommand;
  Path: string;
  M: TMissingFile;
begin
  Result := nil;
  Script := TScriptProgram.Create;
  try
    LoadScriptFile(Script, AFilename);
    for Command in Script do
      if not Command.Disabled and MatchText(Command.Identifier,
        ['command.pythonfile', 'command.powershellfile', 'command.run',
        'block.include', 'jvcsutils.batchmodule']) and
        (Command.FindParam('Filename', Path) or
        Command.FindParam('BatchFile', Path)) and not Path.Contains('%') and
        not FileExists(Path) then
      begin
        M.Line := Command.Line;
        M.Filename := Path;
        Result := Result + [M];
      end;
  finally
    Script.Free;
  end;
end;

function DescribeCheck(AProgram: TProgram; const AFilename: string;
  ASuccess: Boolean): string;
var
  Root, Item: TJSONObject;
  Warnings: TJSONArray;
  M: TMissingFile;
  Line: Integer;
  Command: string;
begin
  Root := TJSONObject.Create;
  try
    Root.AddPair('ok', TJSONBool.Create(ASuccess));
    Root.AddPair('file', AFilename);
    if ASuccess then
    begin
      Warnings := TJSONArray.Create;
      Root.AddPair('warnings', Warnings);
      for M in FindMissingFiles(AFilename) do
      begin
        Item := TJSONObject.Create;
        Warnings.AddElement(Item);
        Item.AddPair('line', TJSONNumber.Create(M.Line));
        Item.AddPair('message', Format(stdFileMissing, [M.Filename]));
      end;
    end
    else
    begin
      FindPosition(AProgram.LastError, Line, Command);
      Item := TJSONObject.Create;
      Root.AddPair('error', Item);
      if Line > 0 then
        Item.AddPair('line', TJSONNumber.Create(Line));
      if Command <> '' then
        Item.AddPair('command', Command);
      Item.AddPair('message', AProgram.LastError.Message);
      if AProgram.MissingExtension <> '' then
        Item.AddPair('missing_extension', AProgram.MissingExtension);
    end;
    Result := JsonText(Root);
  finally
    Root.Free;
  end;
end;

const
  // errors first, those which stopped the program before the handled ones. A
  // compiler can report many hints
  MaxDescribedMessages = 100;
  MessageKinds: array [TRunMessageKind] of string = ('error', 'warning',
    'hint');

// The most important messages, in their order
function SelectMessages: TArray<TRunMessage>;
var
  Kind: TRunMessageKind;
  I, Count: Integer;
  Selected: TArray<Boolean>;

  procedure Select(AIsHandled: Boolean);
  var
    I: Integer;
  begin
    for I := 0 to RunMessageCount - 1 do
      if (RunMessage(I).Kind = Kind) and
        (RunMessage(I).IsHandled = AIsHandled) and
        (Count < MaxDescribedMessages) then
      begin
        Selected[I] := True;
        Inc(Count);
      end;
  end;

begin
  Result := nil;
  SetLength(Selected, RunMessageCount);
  Count := 0;
  for Kind := Low(Kind) to High(Kind) do
  begin
    Select(False);
    Select(True);
  end;
  for I := 0 to High(Selected) do
    if Selected[I] then
      Result := Result + [RunMessage(I)];
end;

procedure AddMessages(ARoot: TJSONObject);
var
  Item: TJSONObject;
  Items: TJSONArray;
  M: TRunMessage;
  Position: TProgramError;
  Line: Integer;
  Command: string;
begin
  ARoot.AddPair('errors', TJSONNumber.Create(RunMessageTotal(rmError)));
  ARoot.AddPair('warnings', TJSONNumber.Create(RunMessageTotal(rmWarning)));
  ARoot.AddPair('hints', TJSONNumber.Create(RunMessageTotal(rmHint)));
  Items := TJSONArray.Create;
  ARoot.AddPair('messages', Items);
  Position.Clear;
  Line := 0;
  for M in SelectMessages do
  begin
    Item := TJSONObject.Create;
    Items.AddElement(Item);
    Item.AddPair('kind', MessageKinds[M.Kind]);
    Item.AddPair('text', M.Text);
    if M.Code <> '' then
      Item.AddPair('code', M.Code);
    if M.SourceFile <> '' then
      Item.AddPair('source_file', M.SourceFile);
    if M.SourceLine > 0 then
      Item.AddPair('source_line', TJSONNumber.Create(M.SourceLine));
    // many messages of the same command: the script is only read once
    if (M.Script <> Position.Filename) or (M.Line <> Position.Line) or
      (M.FileLine <> Position.FileLine) then
    begin
      Position.Clear;
      Position.Filename := M.Script;
      Position.Line := M.Line;
      Position.FileLine := M.FileLine;
      FindPosition(Position, Line, Command);
    end;
    if Command <> '' then
      Item.AddPair('command', Command);
    if Line > 0 then
      Item.AddPair('line', TJSONNumber.Create(Line));
    if M.Script <> '' then
      Item.AddPair('file', MaskSecrets(ExpandFileName(M.Script)));
    if M.IsHandled then
      Item.AddPair('handled', TJSONBool.Create(True));
  end;
end;

function DescribeMessages: string;
const
  Formats: array [TRunMessageKind] of string = (stdMessageError,
    stdMessageWarning, stdMessageHint);
var
  Lines: TStringList;
  M: TRunMessage;
  More: Integer;
begin
  Lines := TStringList.Create;
  try
    More := RunMessageTotal(rmError) + RunMessageTotal(rmWarning);
    for M in SelectMessages do
      if M.Kind <> rmHint then
      begin
        Lines.Add(Format(Formats[M.Kind], [M.SourceText]));
        Dec(More);
      end;
    if More > 0 then
      Lines.Add(Format(stdMessageMore, [More]));
    Result := Trim(Lines.Text);
  finally
    Lines.Free;
  end;
end;

function DescribeRun(AProgram: TProgram; ASuccess: Boolean;
  const AError: string): string;
var
  Root, Results, Error: TJSONObject;
  D: TInputDescription;
  E: TProgramError;
  Line: Integer;
  Command: string;
begin
  Root := TJSONObject.Create;
  try
    Root.AddPair('success', TJSONBool.Create(ASuccess));
    Results := TJSONObject.Create;
    Root.AddPair('results', Results);
    if ASuccess then
    begin
      for D in AProgram.GetInputs do
        if D.IsResult then
          Results.AddPair(D.Name, ItemValue(Varhandler.GetItem(D.Name)));
    end
    else
    begin
      E.Clear;
      Line := 0;
      if AError <> '' then
        E.Message := AError
      else if AProgram <> nil then
      begin
        E := AProgram.LastError;
        FindPosition(E, Line, Command);
        if E.Message = '' then
          E.Message := stdRunCanceled;
      end;
      if E.Code = 0 then
        E.Code := DefaultErrorCode;
      // for example the script could not be read
      if not HasOpenError then
        AddErrorMessage(E, NextRunMessage);
      Error := TJSONObject.Create;
      Root.AddPair('error', Error);
      Error.AddPair('message', MaskSecrets(E.Message));
      Error.AddPair('code', TJSONNumber.Create(E.Code));
      if Command <> '' then
        Error.AddPair('command', Command);
      if Line > 0 then
        Error.AddPair('line', TJSONNumber.Create(Line));
      if E.Filename <> '' then
        Error.AddPair('file', MaskSecrets(ExpandFileName(E.Filename)));
    end;
    AddMessages(Root);
    Result := JsonText(Root);
  finally
    Root.Free;
  end;
end;

function DescribeError(AProgram: TProgram): string;
var
  Line: Integer;
  Command: string;
begin
  FindPosition(AProgram.LastError, Line, Command);
  Result := ExpandFileName(AProgram.LastError.Filename);
  if Line > 0 then
    Result := Result + '(' + IntToStr(Line) + ')';
  Result := Result + ': ' + AProgram.LastError.Message;
end;

end.
