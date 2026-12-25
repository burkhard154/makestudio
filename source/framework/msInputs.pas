(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Commands "input" and "result": describe the variables which a program expects
and returns. They are checked before the start, the commands themselves do
nothing. See doc/script-format.md.
-----------------------------------------------------------------------------*)

unit msInputs;

interface

uses
  System.Classes, System.SysUtils, msErrorHandling;

const
  IDINPUT = 'command.input';
  IDRESULT = 'command.result';

  // in the order of the dialog
  InputTypes: array [0 .. 4] of string = ('text', 'number', 'bool', 'file',
    'folder');

  itText = 'text';
  itNumber = 'number';
  itBool = 'bool';
  itFile = 'file';
  itFolder = 'folder';

type
  TInputDescription = record
    Index: Integer; // position of the command in the program
    IsResult: Boolean;
    Name: string;
    Description: string;
    // only inputs
    DataType: string;
    HasDefault: Boolean;
    Default: string;
    Values: TArray<string>; // possible values, empty = all
  end;

  EInputError = class(Exception)
  private
    FIndex: Integer;
    FIsDefault: Boolean;
  public
    constructor CreateIndex(AIndex: Integer; const AMessage: string);
    property Index: Integer read FIndex; // command, -1 = none
    // the default value is wrong, so it is not a mistake of the caller
    property IsDefault: Boolean read FIsDefault write FIsDefault;
  end;

  // Command of a program in the editor or of a file
  TProgramItem = record
    Identifier: string;
    Disabled: Boolean;
    GetParam: TFunc<string, string>;
  end;

  TResultCommand = class(TErrorBlock)
  private
    FVarname: string;
    FDescription: string;
  protected
    function EditItem: WordBool; override; safecall;
    function Get_Caption: WideString; override; safecall;
    function Get_ParamValues(const ParamName: WideString): WideString;
      override; safecall;
    procedure Set_ParamValues(const ParamName: WideString;
      const Value: WideString); override; safecall;
    function Get_ParamNames(Index: Integer): WideString; override; safecall;
    function Get_ParamCount: Integer; override; safecall;
  public
    property Varname: string read FVarname write FVarname;
    property Description: string read FDescription write FDescription;
  end;

  TInputCommand = class(TResultCommand)
  private
    FHasDefault: Boolean;
    FDefault: string;
    FDataType: string;
    FValues: TArray<string>;
  protected
    function Get_Caption: WideString; override; safecall;
    function Get_ParamValues(const ParamName: WideString): WideString;
      override; safecall;
    procedure Set_ParamValues(const ParamName: WideString;
      const Value: WideString); override; safecall;
    function Get_ParamNames(Index: Integer): WideString; override; safecall;
    function Get_ParamCount: Integer; override; safecall;
  public
    constructor CreateBlock(const ACaption: string); override;

    property HasDefault: Boolean read FHasDefault write FHasDefault;
    property Default: string read FDefault write FDefault;
    property DataType: string read FDataType write FDataType;
    property Values: TArray<string> read FValues write FValues;
  end;

// Returns the inputs and results of a program and checks them
function CollectInputs(const AItems: TArray<TProgramItem>)
  : TArray<TInputDescription>;
procedure CheckDescription(const AInput: TInputDescription);
// Checks the text and converts it into the type of the input.
// ABaseDir: start of relative paths
function ConvertInput(const AInput: TInputDescription;
  const AText, ABaseDir: string): Variant;

resourcestring
  stdINPUTCaption = 'Input';
  stdRESULTCaption = 'Result';
  stdErrInputName = '"%s" is not a possible name of a variable';
  stdErrInputTwice = 'The input or result "%s" is described twice';
  stdErrInputPosition =
    'Inputs and results must be at the beginning of the program';
  stdErrInputMissing = 'Missing input: %s';
  stdErrInputUnknown = 'Unknown input "%s". Possible inputs: %s';
  stdErrInputUnknownNone =
    'Unknown input "%s". The program does not describe any inputs';
  stdErrInputNumber = 'Input "%s": a whole number is expected instead of "%s"';
  stdErrInputBool = 'Input "%s": "true" or "false" is expected instead of "%s"';
  stdErrInputValue =
    'Input "%s": "%s" is not possible here. Possible values: %s';
  stdErrInputType = 'Input "%s": unknown type "%s"';
  stdErrResultMissing = 'The program did not set the result "%s"';
  stdInputValue = 'Input "%s" = "%s"';

implementation

uses
  System.StrUtils, msScriptFormat, msEditInput;

const
  stdcVarname = 'Varname';
  stdcDescription = 'Description';
  stdcHasDefault = 'HasDefault';
  stdcValue = 'Value';
  stdcDataType = 'DataType';
  stdcValueCount = 'ValueCount';

{ EInputError }

constructor EInputError.CreateIndex(AIndex: Integer; const AMessage: string);
begin
  inherited Create(AMessage);
  FIndex := AIndex;
end;

{ Check }

procedure CheckDescription(const AInput: TInputDescription);
begin
  if not IsName(AInput.Name) then
    raise EInputError.CreateIndex(AInput.Index, Format(stdErrInputName,
      [AInput.Name]));
  if AInput.IsResult then
    Exit;
  if not MatchStr(AInput.DataType, InputTypes) then
    raise EInputError.CreateIndex(AInput.Index, Format(stdErrInputType,
      [AInput.Name, AInput.DataType]));
  // the value of variables is only known at the start
  if AInput.HasDefault and not AInput.Default.Contains('%') then
    ConvertInput(AInput, AInput.Default, '');
end;

function ConvertInput(const AInput: TInputDescription;
  const AText, ABaseDir: string): Variant;
var
  S: string;
  I, Number: Integer;
begin
  S := AText;
  if AInput.Values <> nil then
  begin
    I := IndexText(S, AInput.Values);
    if I < 0 then
      raise EInputError.CreateIndex(AInput.Index, Format(stdErrInputValue,
        [AInput.Name, S, string.Join(', ', AInput.Values)]));
    S := AInput.Values[I]; // the spelling of the script
  end;

  if AInput.DataType = itNumber then
  begin
    // TryStrToInt also accepts hexadecimal numbers, even "x7"
    if S.ToLower.Contains('x') or S.Contains('$') or
      not TryStrToInt(S, Number) then
      raise EInputError.CreateIndex(AInput.Index, Format(stdErrInputNumber,
        [AInput.Name, S]));
    Result := Number;
  end
  else if AInput.DataType = itBool then
  begin
    if not MatchText(S, ['true', 'false']) then
      raise EInputError.CreateIndex(AInput.Index, Format(stdErrInputBool,
        [AInput.Name, S]));
    Result := SameText(S, 'true');
  end
  else if MatchStr(AInput.DataType, [itFile, itFolder]) then
    Result := ResolvePath(S, ABaseDir)
  else
    Result := S;
end;

function ReadDescription(const AItem: TProgramItem; AIndex: Integer)
  : TInputDescription;
var
  I: Integer;
begin
  Result := Default (TInputDescription);
  Result.Index := AIndex;
  Result.IsResult := SameText(AItem.Identifier, IDRESULT);
  Result.Name := AItem.GetParam(stdcVarname);
  Result.Description := AItem.GetParam(stdcDescription);
  if Result.IsResult then
    Exit;
  Result.HasDefault := AItem.GetParam(stdcHasDefault) = '1';
  if Result.HasDefault then
    Result.Default := AItem.GetParam(stdcValue);
  Result.DataType := AItem.GetParam(stdcDataType);
  for I := 1 to StrToIntDef(AItem.GetParam(stdcValueCount), 0) do
    Result.Values := Result.Values + [AItem.GetParam(stdcValue + IntToStr(I))];
end;

function CollectInputs(const AItems: TArray<TProgramItem>)
  : TArray<TInputDescription>;
var
  I: Integer;
  IsStarted: Boolean;
  New, Other: TInputDescription;
begin
  Result := nil;
  IsStarted := False;
  for I := 0 to High(AItems) do
  begin
    if AItems[I].Disabled or SameText(AItems[I].Identifier, 'command.comment')
    then
      Continue;
    if not MatchText(AItems[I].Identifier, [IDINPUT, IDRESULT]) then
    begin
      IsStarted := True;
      Continue;
    end;
    if IsStarted then
      raise EInputError.CreateIndex(I, stdErrInputPosition);
    New := ReadDescription(AItems[I], I);
    CheckDescription(New);
    for Other in Result do
      if SameText(Other.Name, New.Name) then
        raise EInputError.CreateIndex(I, Format(stdErrInputTwice, [New.Name]));
    Result := Result + [New];
  end;
end;

{ TResultCommand }

function TResultCommand.EditItem: WordBool;
begin
  Result := DlgEditInput(Self);
end;

function TResultCommand.Get_Caption: WideString;
begin
  Result := stdRESULTCaption + ' ' + FVarname;
end;

function TResultCommand.Get_ParamValues(const ParamName: WideString)
  : WideString;
begin
  Result := '';
  if SameText(ParamName, stdcVarname) then
    Result := FVarname
  else if SameText(ParamName, stdcDescription) then
    Result := FDescription;
end;

procedure TResultCommand.Set_ParamValues(const ParamName, Value: WideString);
begin
  if SameText(ParamName, stdcVarname) then
    FVarname := Value
  else if SameText(ParamName, stdcDescription) then
    FDescription := Value;
end;

function TResultCommand.Get_ParamNames(Index: Integer): WideString;
begin
  Result := '';
  case Index of
    0:
      Result := stdcVarname;
    1:
      Result := stdcDescription;
  end;
end;

function TResultCommand.Get_ParamCount: Integer;
begin
  Result := 2;
end;

{ TInputCommand }

constructor TInputCommand.CreateBlock(const ACaption: string);
begin
  inherited CreateBlock(ACaption);
  FDataType := itText;
end;

function TInputCommand.Get_Caption: WideString;
begin
  Result := stdINPUTCaption + ' ' + Varname;
  if FHasDefault then
    if MatchStr(FDataType, [itNumber, itBool]) then
      Result := Result + ' = ' + FDefault
    else
      Result := Result + ' = "' + FDefault + '"';
end;

function TInputCommand.Get_ParamValues(const ParamName: WideString): WideString;
var
  I: Integer;
begin
  if SameText(ParamName, stdcHasDefault) then
    Result := IntToStr(Ord(FHasDefault))
  else if SameText(ParamName, stdcValue) then
    Result := FDefault
  else if SameText(ParamName, stdcDataType) then
    Result := FDataType
  else if SameText(ParamName, stdcValueCount) then
    Result := IntToStr(Length(FValues))
  else if StartsText(stdcValue, ParamName) then
  begin
    I := StrToIntDef(Copy(ParamName, Length(stdcValue) + 1), 0) - 1;
    Result := '';
    if (I >= 0) and (I < Length(FValues)) then
      Result := FValues[I];
  end
  else
    Result := inherited Get_ParamValues(ParamName);
end;

procedure TInputCommand.Set_ParamValues(const ParamName, Value: WideString);
var
  I: Integer;
begin
  if SameText(ParamName, stdcHasDefault) then
    FHasDefault := Value = '1'
  else if SameText(ParamName, stdcValue) then
    FDefault := Value
  else if SameText(ParamName, stdcDataType) then
    FDataType := Value
  else if SameText(ParamName, stdcValueCount) then
  begin
    I := StrToIntDef(Value, 0);
    if I < 0 then
      I := 0;
    SetLength(FValues, I);
  end
  else if StartsText(stdcValue, ParamName) then
  begin
    I := StrToIntDef(Copy(ParamName, Length(stdcValue) + 1), 0) - 1;
    if (I >= 0) and (I < Length(FValues)) then
      FValues[I] := Value;
  end
  else
    inherited Set_ParamValues(ParamName, Value);
end;

function TInputCommand.Get_ParamNames(Index: Integer): WideString;
begin
  case Index of
    0:
      Result := stdcVarname;
    1:
      Result := stdcHasDefault;
    2:
      Result := stdcValue;
    3:
      Result := stdcDataType;
    4:
      Result := stdcDescription;
    5:
      Result := stdcValueCount;
  else
    Result := stdcValue + IntToStr(Index - 5);
  end;
end;

function TInputCommand.Get_ParamCount: Integer;
begin
  Result := 6 + Length(FValues);
end;

end.
