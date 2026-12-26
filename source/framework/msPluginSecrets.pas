(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Helper function for plugins which write commands to a file.
-----------------------------------------------------------------------------*)

unit msPluginSecrets;

interface

uses
  System.SysUtils, makestudio_TLB;

// Replaces the variables, but not the ones with a password. These are passed to
// the program which is started by the next call of ExecCmdLine as environment
// variables with the same name. Replaces all in Make Studio before version 5.
function PluginReplaceVars(const AApplication: IJApplication;
  const AText: string): string;

implementation

function PluginReplaceVars(const AApplication: IJApplication;
  const AText: string): string;
var
  App: IJApplication5;
begin
  if Supports(AApplication, IJApplication5, App) then
    Result := App.ReplaceVarsExceptSecrets(AText)
  else
    Result := AApplication.Variables.ReplaceVarsInString(AText);
end;

end.
