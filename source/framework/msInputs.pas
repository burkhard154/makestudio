(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Commands "input", "result" and "secret": describe the variables which a program
expects and returns, and its passwords. They are checked before the start, the
commands themselves do nothing. See doc/script-format.md.
-----------------------------------------------------------------------------*)

unit msInputs;

interface

uses
  System.Classes, System.SysUtils, msErrorHandling;

const
  IDINPUT = 'command.input';
  IDRESULT = 'command.result';
  IDSECRET = 'command.secret';

  // in the order of the dialog
  InputTypes: array [0 .. 5] of string = ('text', 'number', 'bool', 'file',
    'folder', 'lines');

  itText = 'text';
  itNumber = 'number';
  itBool = 'bool';
  itFile = 'file';
  itFolder = 'folder';
  itLines = 'lines'; // a text, the dialog has a field with several lines

type
  TDescriptionKind = (dkInput, dkResult, dkSecret);

  TInputDescription = record
    Index: Integer; // position of the command in the program
    Kind: TDescriptionKind;
    Name: string;
    Description: string;
    // only inputs
    DataType: string;
    HasDefault: Boolean;
    Default: string;
    Values: TArray<string>; // possible values, empty = all
    // only secrets
    SecretName: string; // empty = name of the variable
    UserVariable: string; // empty = the user name is not needed
    Optional: Boolean; // the variable is empty if the password is missing
    function IsInput: Boolean;
    function IsResult: Boolean;
    function IsSecret: Boolean;
    // empty = optional, and only used if the caller names a password
    function StoredName: string;
    function HasVariable(const AName: string): Boolean;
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

  // The program only contains the name of the password
  TSecretCommand = class(TResultCommand)
  private
    FSecretName: string;
    FUserVariable: string;
    FOptional: Boolean;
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
    property SecretName: string read FSecretName write FSecretName;
    property UserVariable: string read FUserVariable write FUserVariable;
    property Optional: Boolean read FOptional write FOptional;
  end;

  // Commands "description" and "use"
  THeadCommand = class(TErrorBlock)
  private
    FValue: string;
  protected
    function EditItem: WordBool; override; safecall;
    function Get_Caption: WideString; override; safecall;
    function Get_ParamValues(const ParamName: WideString): WideString;
      override; safecall;
    procedure Set_ParamValues(const ParamName: WideString;
      const Value: WideString); override; safecall;
    function Get_ParamNames(Index: Integer): WideString; override; safecall;
    function Get_ParamCount: Integer; override; safecall;
    function GetParamName: string; virtual; abstract;
  public
    property Value: string read FValue write FValue;
  end;

  TDescriptionCommand = class(THeadCommand)
  protected
    function GetParamName: string; override;
  end;

  // Folder of an extension
  TUseCommand = class(THeadCommand)
  protected
    procedure SetFilename(const Filename: WideString); override; safecall;
    function GetParamName: string; override;
  end;

// Returns the inputs, results and secrets of a program and checks them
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
  stdSECRETCaption = 'Secret';
  stdDESCRIPTIONCaption = 'Description';
  stdUSECaption = 'Use extension';
  stdErrInputName = '"%s" is not a possible name of a variable';
  stdErrInputTwice = 'The input, result or secret "%s" is described twice';
  stdErrInputPosition =
    'Inputs, results and secrets must be at the beginning of the program';
  stdErrHeadPosition =
    '"description" and "use" must be at the beginning of the program';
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
  stdErrSecretMissing =
    'Missing password: %s. Store it with "ms /secret set <name>"';
  stdErrResultSecret = 'The result "%s" contains a password';
  stdSecretValue = 'Secret "%s": password "%s"';
  stdSecretOptional = 'Secret "%s": no password, it is optional';
  stdSecretEnvironment =
    'Secret "%s": password "%s" from the environment variable %s';
  stdSecretShort = 'The password "%s" is very short. Everything that looks ' +
    'like it is replaced in the logbook too';

implementation

uses
  System.StrUtils, msScriptFormat, msSecrets, msEditInput, msEditSecret, msEditHead;

const
  stdcVarname = 'Varname';
  stdcDescription = 'Description';
  stdcHasDefault = 'HasDefault';
  stdcValue = 'Value';
  stdcDataType = 'DataType';
  stdcValueCount = 'ValueCount';
  stdcSecretName = 'SecretName';
  stdcUserVariable = 'UserVariable';
  stdcOptional = 'Optional';

{ TInputDescription }

function TInputDescription.IsInput: Boolean;
begin
  Result := Kind = dkInput;
end;

function TInputDescription.IsResult: Boolean;
begin
  Result := Kind = dkResult;
end;

function TInputDescription.IsSecret: Boolean;
begin
  Result := Kind = dkSecret;
end;

function TInputDescription.StoredName: string;
begin
  Result := SecretName;
  if (Result = '') and not Optional then
    Result := Name;
end;

function TInputDescription.HasVariable(const AName: string): Boolean;
begin
  Result := (AName <> '') and
    (SameText(Name, AName) or SameText(UserVariable, AName));
end;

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
  if AInput.IsSecret then
  begin
    if (AInput.UserVariable <> '') and not IsName(AInput.UserVariable) then
      raise EInputError.CreateIndex(AInput.Index, Format(stdErrInputName,
        [AInput.UserVariable]));
    if SameText(AInput.UserVariable, AInput.Name) then
      raise EInputError.CreateIndex(AInput.Index, Format(stdErrInputTwice,
        [AInput.Name]));
    try
      if AInput.StoredName <> '' then
        CheckSecretName(AInput.StoredName);
    except
      on E: Exception do
        raise EInputError.CreateIndex(AInput.Index, E.Message);
    end;
  end;
  if not AInput.IsInput then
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
  if SameText(AItem.Identifier, IDRESULT) then
    Result.Kind := dkResult
  else if SameText(AItem.Identifier, IDSECRET) then
  begin
    Result.Kind := dkSecret;
    Result.SecretName := AItem.GetParam(stdcSecretName);
    Result.UserVariable := AItem.GetParam(stdcUserVariable);
    Result.Optional := AItem.GetParam(stdcOptional) = '1';
  end;
  Result.Name := AItem.GetParam(stdcVarname);
  Result.Description := AItem.GetParam(stdcDescription);
  if not Result.IsInput then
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
    if MatchText(AItems[I].Identifier, [IdDescription, IdUse]) then
    begin
      if IsStarted then
        raise EInputError.CreateIndex(I, stdErrHeadPosition);
      Continue;
    end;
    if not MatchText(AItems[I].Identifier, [IDINPUT, IDRESULT,
      IDSECRET]) then
    begin
      IsStarted := True;
      Continue;
    end;
    if IsStarted then
      raise EInputError.CreateIndex(I, stdErrInputPosition);
    New := ReadDescription(AItems[I], I);
    CheckDescription(New);
    for Other in Result do
    begin
      if Other.HasVariable(New.Name) then
        raise EInputError.CreateIndex(I, Format(stdErrInputTwice, [New.Name]));
      if Other.HasVariable(New.UserVariable) then
        raise EInputError.CreateIndex(I, Format(stdErrInputTwice,
          [New.UserVariable]));
    end;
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

{ THeadCommand }

function THeadCommand.EditItem: WordBool;
begin
  Result := DlgEditHead(Self);
end;

function THeadCommand.Get_Caption: WideString;
begin
  if Self is TUseCommand then
    Result := stdUSECaption + ' - <' + FValue + '>'
  else
    Result := stdDESCRIPTIONCaption + ' - ' +
      FValue.Replace(#13, '').Replace(#10, ' ');
end;

function THeadCommand.Get_ParamValues(const ParamName: WideString): WideString;
begin
  Result := '';
  if SameText(ParamName, GetParamName) then
    Result := FValue;
end;

procedure THeadCommand.Set_ParamValues(const ParamName, Value: WideString);
begin
  if SameText(ParamName, GetParamName) then
    FValue := Value;
end;

function THeadCommand.Get_ParamNames(Index: Integer): WideString;
begin
  Result := GetParamName;
end;

function THeadCommand.Get_ParamCount: Integer;
begin
  Result := 1;
end;

function TDescriptionCommand.GetParamName: string;
begin
  Result := stdcValue;
end;

function TUseCommand.GetParamName: string;
begin
  Result := 'Filename';
end;

procedure TUseCommand.SetFilename(const Filename: WideString);
begin
  FValue := Filename;
end;

{ TSecretCommand }

function TSecretCommand.EditItem: WordBool;
begin
  Result := DlgEditSecret(Self);
end;

function TSecretCommand.Get_Caption: WideString;
begin
  Result := stdSECRETCaption + ' ' + Varname;
  if FSecretName <> '' then
    Result := Result + ' from "' + FSecretName + '"';
end;

function TSecretCommand.Get_ParamValues(const ParamName: WideString)
  : WideString;
begin
  if SameText(ParamName, stdcSecretName) then
    Result := FSecretName
  else if SameText(ParamName, stdcUserVariable) then
    Result := FUserVariable
  else if SameText(ParamName, stdcOptional) then
    Result := IntToStr(Ord(FOptional))
  else
    Result := inherited Get_ParamValues(ParamName);
end;

procedure TSecretCommand.Set_ParamValues(const ParamName, Value: WideString);
begin
  if SameText(ParamName, stdcSecretName) then
    FSecretName := Value
  else if SameText(ParamName, stdcUserVariable) then
    FUserVariable := Value
  else if SameText(ParamName, stdcOptional) then
    FOptional := Value = '1'
  else
    inherited Set_ParamValues(ParamName, Value);
end;

function TSecretCommand.Get_ParamNames(Index: Integer): WideString;
begin
  Result := '';
  case Index of
    0:
      Result := stdcVarname;
    1:
      Result := stdcSecretName;
    2:
      Result := stdcUserVariable;
    3:
      Result := stdcDescription;
    4:
      Result := stdcOptional;
  end;
end;

function TSecretCommand.Get_ParamCount: Integer;
begin
  Result := 5;
end;

end.
