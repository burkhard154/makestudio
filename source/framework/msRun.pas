(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Command "run": executes another script with its own variables. The execution
itself is part of TCommand in msProgram. See doc/script-format.md.
-----------------------------------------------------------------------------*)

unit msRun;

interface

uses
  System.Classes, System.SysUtils, System.Generics.Collections,
  msErrorHandling, msVarHandler, msInputs, msJson;

const
  IDRUN = 'command.run';

type
  TNamePair = TPair<string, string>;
  TNamePairs = TArray<TNamePair>;

  // Command with inputs and results. Its other parameters are the first ones
  TPairsCommand = class(TErrorBlock)
  private
    FInputs: TNamePairs;
    FResults: TNamePairs;
  protected
    function GetFirstCount: Integer; virtual; abstract;
    function GetFirstName(AIndex: Integer): string; virtual; abstract;
    function Get_PreviewText: WideString; override; safecall;
    function Get_ParamValues(const ParamName: WideString): WideString;
      override; safecall;
    procedure Set_ParamValues(const ParamName: WideString;
      const Value: WideString); override; safecall;
    function Get_ParamNames(Index: Integer): WideString; override; safecall;
    function Get_ParamCount: Integer; override; safecall;
  public
    // name of the input -> value
    property Inputs: TNamePairs read FInputs write FInputs;
    // name of the result -> variable of the caller
    property Results: TNamePairs read FResults write FResults;
  end;

  TRunCommand = class(TPairsCommand)
  private
    FFilename: string;
  protected
    function GetFirstCount: Integer; override;
    function GetFirstName(AIndex: Integer): string; override;
    function EditItem: WordBool; override; safecall;
    procedure SetFilename(const Filename: WideString); override; safecall;
    function Get_Caption: WideString; override; safecall;
    function Get_ParamValues(const ParamName: WideString): WideString;
      override; safecall;
    procedure Set_ParamValues(const ParamName: WideString;
      const Value: WideString); override; safecall;
  public
    property Filename: string read FFilename write FFilename;
  end;

  // Hides all variables except the ones of the system. Restore brings them
  // back and removes the new ones
  TVariableScope = class
  private type
    TSavedVariable = record
      Name, Category, Hint, FullFormatText: string;
      Item: TJsonItem;
    end;
  private
    FVarhandler: TxVarHandler;
    FVariables: TArray<TSavedVariable>;
    procedure RemoveVariables;
  public
    constructor Create(AVarhandler: TxVarHandler);
    procedure Restore;
  end;

// Inputs or results of the command
function ReadRunPairs(AGetParam: TFunc<string, string>;
  AInputs: Boolean): TNamePairs;

// Checks the names of the command before the script is started
procedure CheckRunNames(const AFilename: string;
  const ADescriptions: TArray<TInputDescription>;
  const AInputs, AResults: TNamePairs);

resourcestring
  stdRUNCaption = 'Run script';
  stdRunStarted = 'Script "%s" started...';
  stdRunFinished = 'Script "%s" finished';
  stdRunResult = 'Result "%s" saved in variable "%s" = "%s"';
  stdErrRunFileNotFound = 'Script "%s" not found!';
  stdErrRunInputTwice = 'The input "%s" is given twice';
  stdErrRunResultUnknown = 'The script "%s" does not describe a result "%s"';

implementation

uses
  System.StrUtils, msResources, msScriptFormat, msEditRun;

const
  stdcFilename = 'Filename';
  stdcInputCount = 'InputCount';
  stdcInputName = 'InputName';
  stdcInputValue = 'InputValue';
  stdcResultCount = 'ResultCount';
  stdcResultName = 'ResultName';
  stdcResultVariable = 'ResultVariable';

function ReadRunPairs(AGetParam: TFunc<string, string>;
  AInputs: Boolean): TNamePairs;
var
  I: Integer;
begin
  Result := nil;
  for I := 1 to StrToIntDef(AGetParam(IfThen(AInputs, stdcInputCount,
    stdcResultCount)), 0) do
    Result := Result + [TNamePair.Create(
      AGetParam(IfThen(AInputs, stdcInputName, stdcResultName) + I.ToString),
      AGetParam(IfThen(AInputs, stdcInputValue, stdcResultVariable) +
      I.ToString))];
end;

procedure CheckRunNames(const AFilename: string;
  const ADescriptions: TArray<TInputDescription>;
  const AInputs, AResults: TNamePairs);

  function IsDescribed(const AName: string; AKind: TDescriptionKind)
    : Boolean;
  var
    D: TInputDescription;
  begin
    Result := False;
    for D in ADescriptions do
      Result := Result or (D.Kind = AKind) and
        SameText(D.Name, AName);
  end;

var
  I, J: Integer;
  D: TInputDescription;
  Names, Missing: string;
  IsGiven: Boolean;
begin
  Names := '';
  Missing := '';
  for D in ADescriptions do
    if D.IsInput then
    begin
      Names := Names + IfThen(Names <> '', ', ') + D.Name;
      IsGiven := D.HasDefault;
      for I := 0 to High(AInputs) do
        IsGiven := IsGiven or SameText(AInputs[I].Key, D.Name);
      if not IsGiven then
        Missing := Missing + IfThen(Missing <> '', ', ') + D.Name;
    end;

  for I := 0 to High(AInputs) do
  begin
    for J := 0 to I - 1 do
      if SameText(AInputs[I].Key, AInputs[J].Key) then
        raise EInputError.CreateIndex(-1, Format(stdErrRunInputTwice,
          [AInputs[I].Key]));
    if not IsDescribed(AInputs[I].Key, dkInput) then
      if Names = '' then
        raise EInputError.CreateIndex(-1, Format(stdErrInputUnknownNone,
          [AInputs[I].Key]))
      else
        raise EInputError.CreateIndex(-1, Format(stdErrInputUnknown,
          [AInputs[I].Key, Names]));
  end;
  if Missing <> '' then
    raise EInputError.CreateIndex(-1, Format(stdErrInputMissing, [Missing]));

  for I := 0 to High(AResults) do
  begin
    if not IsDescribed(AResults[I].Key, dkResult) then
      raise EInputError.CreateIndex(-1, Format(stdErrRunResultUnknown,
        [AFilename, AResults[I].Key]));
    if not IsName(AResults[I].Value) then
      raise EInputError.CreateIndex(-1, Format(stdErrInputName,
        [AResults[I].Value]));
  end;
end;

{ TPairsCommand }

function TPairsCommand.Get_PreviewText: WideString;
var
  P: TNamePair;
  S: string;
begin
  S := '';
  for P in FInputs do
    S := S + P.Key + ' = ' + P.Value + sLineBreak;
  for P in FResults do
    S := S + P.Key + ' -> ' + P.Value + sLineBreak;
  Result := S;
end;

// Number behind the prefix as index, -1 = another parameter
function PairIndex(const APrefix, AName: string;
  const APairs: TNamePairs): Integer;
begin
  Result := -1;
  if StartsText(APrefix, AName) then
    Result := StrToIntDef(Copy(AName, Length(APrefix) + 1), 0) - 1;
  if Result >= Length(APairs) then
    Result := -1;
end;

function TPairsCommand.Get_ParamValues(const ParamName: WideString)
  : WideString;
begin
  Result := '';
  if SameText(ParamName, stdcInputCount) then
    Result := IntToStr(Length(FInputs))
  else if SameText(ParamName, stdcResultCount) then
    Result := IntToStr(Length(FResults))
  else if PairIndex(stdcInputName, ParamName, FInputs) >= 0 then
    Result := FInputs[PairIndex(stdcInputName, ParamName, FInputs)].Key
  else if PairIndex(stdcInputValue, ParamName, FInputs) >= 0 then
    Result := FInputs[PairIndex(stdcInputValue, ParamName, FInputs)].Value
  else if PairIndex(stdcResultName, ParamName, FResults) >= 0 then
    Result := FResults[PairIndex(stdcResultName, ParamName, FResults)].Key
  else if PairIndex(stdcResultVariable, ParamName, FResults) >= 0 then
    Result := FResults[PairIndex(stdcResultVariable, ParamName,
      FResults)].Value;
end;

procedure TPairsCommand.Set_ParamValues(const ParamName, Value: WideString);
begin
  if SameText(ParamName, stdcInputCount) then
    SetLength(FInputs, Abs(StrToIntDef(Value, 0)))
  else if SameText(ParamName, stdcResultCount) then
    SetLength(FResults, Abs(StrToIntDef(Value, 0)))
  else if PairIndex(stdcInputName, ParamName, FInputs) >= 0 then
    FInputs[PairIndex(stdcInputName, ParamName, FInputs)].Key := Value
  else if PairIndex(stdcInputValue, ParamName, FInputs) >= 0 then
    FInputs[PairIndex(stdcInputValue, ParamName, FInputs)].Value := Value
  else if PairIndex(stdcResultName, ParamName, FResults) >= 0 then
    FResults[PairIndex(stdcResultName, ParamName, FResults)].Key := Value
  else if PairIndex(stdcResultVariable, ParamName, FResults) >= 0 then
    FResults[PairIndex(stdcResultVariable, ParamName, FResults)].Value :=
      Value;
end;

// The same order as in the description of the command in msScriptFormat
function TPairsCommand.Get_ParamNames(Index: Integer): WideString;
var
  Count: Integer;
begin
  if Index < GetFirstCount then
    Exit(GetFirstName(Index));
  Dec(Index, GetFirstCount);
  Count := Length(FInputs);
  if Index = 0 then
    Exit(stdcInputCount);
  Dec(Index);
  if Index < Count then
    Exit(stdcInputName + IntToStr(Index + 1));
  Dec(Index, Count);
  if Index < Count then
    Exit(stdcInputValue + IntToStr(Index + 1));
  Dec(Index, Count);
  Count := Length(FResults);
  if Index = 0 then
    Exit(stdcResultCount);
  Dec(Index);
  if Index < Count then
    Exit(stdcResultName + IntToStr(Index + 1));
  Result := stdcResultVariable + IntToStr(Index - Count + 1);
end;

function TPairsCommand.Get_ParamCount: Integer;
begin
  Result := GetFirstCount + 2 + 2 * Length(FInputs) + 2 * Length(FResults);
end;

{ TRunCommand }

function TRunCommand.EditItem: WordBool;
begin
  Result := DlgEditRun(Self);
end;

procedure TRunCommand.SetFilename(const Filename: WideString);
begin
  FFilename := Filename;
end;

function TRunCommand.Get_Caption: WideString;
begin
  Result := stdRUNCaption + ' - <' + FFilename + '>';
end;

function TRunCommand.GetFirstCount: Integer;
begin
  Result := 1;
end;

function TRunCommand.GetFirstName(AIndex: Integer): string;
begin
  Result := stdcFilename;
end;

function TRunCommand.Get_ParamValues(const ParamName: WideString): WideString;
begin
  if SameText(ParamName, stdcFilename) then
    Result := FFilename
  else
    Result := inherited Get_ParamValues(ParamName);
end;

procedure TRunCommand.Set_ParamValues(const ParamName, Value: WideString);
begin
  if SameText(ParamName, stdcFilename) then
    FFilename := Value
  else
    inherited Set_ParamValues(ParamName, Value);
end;

{ TVariableScope }

constructor TVariableScope.Create(AVarhandler: TxVarHandler);
var
  I: Integer;
begin
  inherited Create;
  FVarhandler := AVarhandler;
  SetLength(FVariables, FVarhandler.Vars.Count);
  for I := 0 to High(FVariables) do
    with TxVar(FVarhandler.Vars.Items[I]) do
    begin
      FVariables[I].Name := Varname;
      FVariables[I].Category := Category;
      FVariables[I].Hint := Hint;
      FVariables[I].FullFormatText := FullFormatText;
      FVariables[I].Item := FVarhandler.GetItem(Varname);
    end;
  RemoveVariables;
end;

procedure TVariableScope.RemoveVariables;
var
  I: Integer;
begin
  for I := FVarhandler.Vars.Count - 1 downto 0 do
    if TxVar(FVarhandler.Vars.Items[I]).Category <> stSystemCategory then
      FVarhandler.Vars.Delete(I);
end;

procedure TVariableScope.Restore;
var
  V: TSavedVariable;
begin
  RemoveVariables;
  // the variables of the system still exist, but can have another value
  for V in FVariables do
  begin
    FVarhandler.AddVar(V.Name, V.Category, V.Hint, V.FullFormatText);
    FVarhandler.SetItem(V.Name, V.Item);
  end;
end;

end.
