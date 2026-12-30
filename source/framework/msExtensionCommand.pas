(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Command of an extension folder, for example "signing.sign". The script is executed
like the one of "run", this is part of TCommand in msProgram.
-----------------------------------------------------------------------------*)

unit msExtensionCommand;

interface

uses
  System.Classes, System.SysUtils, msInputs, msRun, msExtensions;

type
  TExtensionCommand = class(TPairsCommand)
  private
    FName: string; // folder and script
    // Only the ones which are given. Input_NAME or Password_NAME -> value
    FValues: TNamePairs;
    function GetMainValue: string;
  protected
    function GetFirstCount: Integer; override;
    function GetFirstName(AIndex: Integer): string; override;
    function Get_Caption: WideString; override; safecall;
    function Get_PreviewText: WideString; override; safecall;
    function Get_ParamValues(const ParamName: WideString): WideString;
      override; safecall;
    procedure Set_ParamValues(const ParamName: WideString;
      const Value: WideString); override; safecall;
    function Get_ParamNames(Index: Integer): WideString; override; safecall;
    function Get_ParamCount: Integer; override; safecall;
  public
    constructor CreateBlock(const ACaption: string); override;
    // Name of the input or password -> value
    function GetValues(const APrefix: string): TNamePairs;
    // Everything that is known before the start. Raises EInputError
    procedure Check(AExtension: TExtensionDescription);
    // Passwords of the script, with the names which are given here
    function GetSecrets(AExtension: TExtensionDescription)
      : TArray<TInputDescription>;
    property Name: string read FName;
    property Values: TNamePairs read FValues write FValues;
  end;

resourcestring
  stdErrExtensionPassword = 'The command does not use a password "%s"';

implementation

uses
  System.StrUtils, msSecrets;

function FindName(const AValues: TNamePairs; const AName: string): Integer;
begin
  for Result := 0 to High(AValues) do
    if SameText(AValues[Result].Key, AName) then
      Exit;
  Result := -1;
end;

constructor TExtensionCommand.CreateBlock(const ACaption: string);
begin
  inherited CreateBlock(ACaption);
  FName := ACaption;
end;

// The first value is the main value if it is given, see TExtensionDescription
function TExtensionCommand.GetMainValue: string;
begin
  Result := '';
  if (FValues <> nil) and StartsText(InputPrefix, FValues[0].Key) then
    Result := FValues[0].Value;
  if Result.IndexOfAny([#10, #13]) >= 0 then
    Result := Result.Substring(0, Result.IndexOfAny([#10, #13])) + '...';
end;

function TExtensionCommand.Get_Caption: WideString;
begin
  Result := FName;
  if GetMainValue <> '' then
    Result := Result + ' - <' + GetMainValue + '>';
end;

function TExtensionCommand.Get_PreviewText: WideString;
var
  P: TNamePair;
  S: string;
begin
  S := '';
  for P in FValues do
    S := S + Copy(P.Key, Pos('_', P.Key) + 1) + ' = ' + P.Value + sLineBreak;
  Result := S + inherited Get_PreviewText;
end;

function TExtensionCommand.GetFirstCount: Integer;
begin
  Result := Length(FValues);
end;

function TExtensionCommand.GetFirstName(AIndex: Integer): string;
begin
  Result := FValues[AIndex].Key;
end;

// There are no parameters InputCount and so on
function TExtensionCommand.Get_ParamCount: Integer;
begin
  Result := Length(FValues) + 1 + 2 * Length(Results);
end;

function TExtensionCommand.Get_ParamNames(Index: Integer): WideString;
begin
  if Index >= Length(FValues) then
    Inc(Index);
  Result := inherited Get_ParamNames(Index);
end;

function TExtensionCommand.Get_ParamValues(const ParamName: WideString)
  : WideString;
var
  I: Integer;
begin
  I := FindName(FValues, ParamName);
  if I >= 0 then
    Result := FValues[I].Value
  else
    Result := inherited Get_ParamValues(ParamName);
end;

procedure TExtensionCommand.Set_ParamValues(const ParamName, Value: WideString);
var
  I: Integer;
begin
  if not StartsText(InputPrefix, ParamName) and
    not StartsText(PasswordPrefix, ParamName) then
  begin
    inherited Set_ParamValues(ParamName, Value);
    Exit;
  end;
  I := FindName(FValues, ParamName);
  if I < 0 then
    FValues := FValues + [TNamePair.Create(ParamName, Value)]
  else
    FValues[I].Value := Value;
end;

function TExtensionCommand.GetValues(const APrefix: string): TNamePairs;
var
  P: TNamePair;
begin
  Result := nil;
  for P in FValues do
    if StartsText(APrefix, P.Key) then
      Result := Result + [TNamePair.Create(Copy(P.Key, Length(APrefix) + 1),
        P.Value)];
end;

procedure TExtensionCommand.Check(AExtension: TExtensionDescription);
var
  D: TInputDescription;
  Inputs, Passwords: TNamePairs;
  P: TNamePair;
  I: Integer;
  IsKnown: Boolean;
begin
  Inputs := GetValues(InputPrefix);
  Passwords := GetValues(PasswordPrefix);
  CheckRunNames(AExtension.Filename, AExtension.Items, Inputs, Results);
  for P in Passwords do
  begin
    IsKnown := False;
    for D in AExtension.Items do
      IsKnown := IsKnown or D.IsSecret and SameText(D.Name, P.Key);
    if not IsKnown then
      raise EInputError.CreateIndex(-1, Format(stdErrExtensionPassword, [P.Key]));
    try
      CheckSecretName(P.Value);
    except
      on E: Exception do
        raise EInputError.CreateIndex(-1, E.Message);
    end;
  end;
  // the value of variables is only known when the command is executed
  for D in AExtension.Items do
    if D.IsInput then
    begin
      I := FindName(Inputs, D.Name);
      if (I >= 0) and not Inputs[I].Value.Contains('%') then
        ConvertInput(D, Inputs[I].Value, '');
    end;
end;

function TExtensionCommand.GetSecrets(AExtension: TExtensionDescription)
  : TArray<TInputDescription>;
var
  D, Secret: TInputDescription;
  I: Integer;
begin
  Result := nil;
  for D in AExtension.Items do
    if D.IsSecret then
    begin
      Secret := D;
      I := FindName(FValues, ParamOriginal(D));
      if I >= 0 then
      begin
        // a password which is named here must exist
        Secret.SecretName := FValues[I].Value;
        Secret.Optional := False;
      end;
      Result := Result + [Secret];
    end;
end;

end.
