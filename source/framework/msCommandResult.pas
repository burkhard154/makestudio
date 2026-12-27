(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Result of the running command, which the setting "result" saves in a variable.
-----------------------------------------------------------------------------*)

unit msCommandResult;

interface

uses
  msJson;

// Is called before each command
procedure ResetCommandResult(AWanted: Boolean);
function CommandResultWanted: Boolean;
// Called by the command itself (IJApplication4.SetResult)
procedure SetCommandResult(const AValue: OleVariant); overload;
// Numbers with decimals are texts with a mark, see TJsonItem
procedure SetCommandResult(const AItem: TJsonItem); overload;
function GetCommandResult(out AItem: TJsonItem): Boolean;

resourcestring
  stdErrResultType = 'The result must be a text, a number or a logical value';

implementation

uses
  System.SysUtils, System.Variants;

var
  IsWanted, HasResult: Boolean;
  CommandResult: TJsonItem;

procedure ResetCommandResult(AWanted: Boolean);
begin
  IsWanted := AWanted;
  HasResult := False;
  CommandResult := Default (TJsonItem);
end;

function CommandResultWanted: Boolean;
begin
  Result := IsWanted;
end;

procedure SetCommandResult(const AValue: OleVariant);
begin
  if not (VarIsStr(AValue) or VarIsNumeric(AValue)) then
    raise Exception.Create(stdErrResultType);
  CommandResult := Default (TJsonItem);
  CommandResult.Value := AValue;
  HasResult := True;
end;

procedure SetCommandResult(const AItem: TJsonItem);
begin
  SetCommandResult(AItem.Value);
  CommandResult.IsNumber := AItem.IsNumber;
end;

function GetCommandResult(out AItem: TJsonItem): Boolean;
begin
  Result := HasResult;
  if Result then
    AItem := CommandResult;
end;

end.
