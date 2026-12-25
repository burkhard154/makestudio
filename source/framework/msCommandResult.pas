(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Result of the running command, which the setting "result" saves in a variable.
-----------------------------------------------------------------------------*)

unit msCommandResult;

interface

// Is called before each command
procedure ResetCommandResult(AWanted: Boolean);
function CommandResultWanted: Boolean;
// Called by the command itself (IJApplication4.SetResult)
procedure SetCommandResult(const AValue: OleVariant);
function GetCommandResult(out AValue: OleVariant): Boolean;

resourcestring
  stdErrResultType = 'The result must be a text, a number or a logical value';

implementation

uses
  System.SysUtils, System.Variants;

var
  IsWanted, HasResult: Boolean;
  CommandResult: OleVariant;

procedure ResetCommandResult(AWanted: Boolean);
begin
  IsWanted := AWanted;
  HasResult := False;
  VarClear(Variant(CommandResult));
end;

function CommandResultWanted: Boolean;
begin
  Result := IsWanted;
end;

procedure SetCommandResult(const AValue: OleVariant);
begin
  if not (VarIsStr(AValue) or VarIsNumeric(AValue)) then
    raise Exception.Create(stdErrResultType);
  CommandResult := AValue;
  HasResult := True;
end;

function GetCommandResult(out AValue: OleVariant): Boolean;
begin
  Result := HasResult;
  if Result then
    AValue := CommandResult;
end;

end.
