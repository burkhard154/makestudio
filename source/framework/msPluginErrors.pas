(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Helper functions for plugins to describe an error.
Plugins written with an older version work without this unit.
-----------------------------------------------------------------------------*)

unit msPluginErrors;

interface

uses
  System.SysUtils, makestudio_TLB;

// Describes the error of the running command. Call it before ExecuteItem
// returns False. ACode = 0: Make Studio uses the exit code of the last program
// started by ExecCmdLine. Does nothing in Make Studio before 4.2.
procedure SetPluginError(const AApplication: IInterface; ACode: Integer;
  const AMessage: string);

// Passes the message of an exception to Make Studio. Use it to override
// SafeCallException in the class which implements ICommand, otherwise the
// message gets lost ("Catastrophic failure").
function PluginSafeCallException(ExceptObject: TObject; ExceptAddr: Pointer)
  : HResult;

implementation

uses
  System.Win.ComObj;

procedure SetPluginError(const AApplication: IInterface; ACode: Integer;
  const AMessage: string);
var
  App: IJApplication3;
begin
  if Supports(AApplication, IJApplication3, App) then
    App.SetErrorInfo(ACode, AMessage);
end;

function PluginSafeCallException(ExceptObject: TObject; ExceptAddr: Pointer)
  : HResult;
begin
  Result := HandleSafeCallException(ExceptObject, ExceptAddr, ICommand, '', '');
end;

end.
