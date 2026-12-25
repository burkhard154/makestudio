(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Information for other programs as JSON: inputs and results of a script, and
the result of a run. See doc/script-format.md.
-----------------------------------------------------------------------------*)

unit msDescribe;

interface

uses
  System.SysUtils, msProgram;

// Inputs and results of a file, without plugins and without running it
function DescribeScript(const AFilename: string): string;
// Result of the last run, AError is used if the program was not started at all
function DescribeRun(AProgram: TProgram; ASuccess: Boolean;
  const AError: string = ''): string;
// "file(line): message" for the last error of the program
function DescribeError(AProgram: TProgram): string;

implementation

uses
  System.JSON, System.Variants, msErrorHandling, msInputs, msScriptFormat,
  msGlobals;

resourcestring
  stdRunCanceled = 'The program was canceled';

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

function DescribeScript(const AFilename: string): string;
var
  Script: TScriptProgram;
  Root, Item: TJSONObject;
  Inputs, Results, Values: TJSONArray;
  D: TInputDescription;
  S: string;
begin
  Script := TScriptProgram.Create;
  Root := TJSONObject.Create;
  try
    LoadScriptFile(Script, AFilename);
    Root.AddPair('file', ExpandFileName(AFilename));
    Inputs := TJSONArray.Create;
    Root.AddPair('inputs', Inputs);
    Results := TJSONArray.Create;
    Root.AddPair('results', Results);
    try
      for D in CollectInputs(FileItems(Script)) do
      begin
        Item := TJSONObject.Create;
        if D.IsResult then
          Results.AddElement(Item)
        else
          Inputs.AddElement(Item);
        Item.AddPair('name', D.Name);
        if not D.IsResult then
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
    except
      on E: EInputError do
        raise EScriptError.CreateLine(Script[E.Index].Line, E.Message);
    end;
    Result := JsonText(Root);
  finally
    Root.Free;
    Script.Free;
  end;
end;

// The program only knows the number of the command, the file has more lines
procedure FindPosition(const AError: TProgramError; ALoadLine: Integer;
  out ALine: Integer; out ACommand: string);
var
  Script: TScriptProgram;
begin
  ACommand := '';
  ALine := ALoadLine;
  if (ALine > 0) or (AError.Line <= 0) or not FileExists(AError.Filename) then
    Exit;
  Script := TScriptProgram.Create;
  try
    try
      LoadScriptFile(Script, AError.Filename);
      if AError.Line <= Script.Count then
      begin
        ALine := Script[AError.Line - 1].Line;
        ACommand := ShortCommandName(Script[AError.Line - 1]);
      end;
    except
      on Exception do
        ; // changed since the start: the position is not known
    end;
  finally
    Script.Free;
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
          Results.AddPair(D.Name, JsonValue(Varhandler.GetVar(D.Name)));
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
        FindPosition(E, AProgram.LoadErrorLine, Line, Command);
        if E.Message = '' then
          E.Message := stdRunCanceled;
      end;
      if E.Code = 0 then
        E.Code := DefaultErrorCode;
      Error := TJSONObject.Create;
      Root.AddPair('error', Error);
      Error.AddPair('message', E.Message);
      Error.AddPair('code', TJSONNumber.Create(E.Code));
      if Command <> '' then
        Error.AddPair('command', Command);
      if Line > 0 then
        Error.AddPair('line', TJSONNumber.Create(Line));
      if E.Filename <> '' then
        Error.AddPair('file', ExpandFileName(E.Filename));
    end;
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
  FindPosition(AProgram.LastError, AProgram.LoadErrorLine, Line, Command);
  Result := ExpandFileName(AProgram.LastError.Filename);
  if Line > 0 then
    Result := Result + '(' + IntToStr(Line) + ')';
  Result := Result + ': ' + AProgram.LastError.Message;
end;

end.
