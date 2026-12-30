(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Helper functions for plugins to report errors, warnings and hints.
-----------------------------------------------------------------------------*)

unit msPluginMessages;

interface

uses
  System.SysUtils, makestudio_TLB, msMessageParser;

// Adds a message to the list of errors and warnings. An error does not stop the
// program, for this ExecuteItem returns False. ACode is the number the tool
// uses, for example "E2003". Does nothing in Make Studio before version 5.
procedure AddPluginMessage(const AApplication: IInterface; AKind: EMessageKind;
  const AText: string; const ACode: string = ''; const AFilename: string = '';
  ALine: Integer = 0);

// For the output of a tool: adds the line if it is an error or a warning
procedure AddToolMessage(const AApplication: IInterface; const ALine: string);

implementation

procedure AddPluginMessage(const AApplication: IInterface; AKind: EMessageKind;
  const AText, ACode, AFilename: string; ALine: Integer);
var
  App: IJApplication6;
begin
  if Supports(AApplication, IJApplication6, App) then
    App.AddMessage(AKind, AText, ACode, AFilename, ALine);
end;

procedure AddToolMessage(const AApplication: IInterface; const ALine: string);
var
  M: TToolMessage;
begin
  if ParseToolMessage(ALine, M) then
    AddPluginMessage(AApplication, M.Kind, M.Text, M.Code, M.Filename, M.Line);
end;

end.
