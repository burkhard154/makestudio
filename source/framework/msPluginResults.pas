(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Helper functions for plugins to return the result of a command.
-----------------------------------------------------------------------------*)

unit msPluginResults;

interface

uses
  System.SysUtils, makestudio_TLB;

// True if the script saves the result of the running command in a variable.
// Always False in Make Studio before version 5.
function PluginResultWanted(const AApplication: IInterface): Boolean;

// Returns the result of the running command. Call it before ExecuteItem
// returns True. A list is a text with one entry per line. Does nothing in Make
// Studio before version 5.
procedure SetPluginResult(const AApplication: IInterface;
  const AValue: OleVariant);

implementation

function PluginResultWanted(const AApplication: IInterface): Boolean;
var
  App: IJApplication4;
begin
  Result := Supports(AApplication, IJApplication4, App) and App.ResultWanted;
end;

procedure SetPluginResult(const AApplication: IInterface;
  const AValue: OleVariant);
var
  App: IJApplication4;
begin
  if Supports(AApplication, IJApplication4, App) then
    App.SetResult(AValue);
end;

end.
