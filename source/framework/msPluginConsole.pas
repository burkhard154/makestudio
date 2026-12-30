(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Command line "ms /plugin": lists the plugins (DLLs) and drafts the descriptions
of their commands
-----------------------------------------------------------------------------*)

unit msPluginConsole;

interface

// Returns the exit code
function RunPluginCommand: Integer;

implementation

uses
  System.SysUtils, JclAnsiStrings, makestudio_TLB, msGlobals, msUtils, msCommandDraft;

resourcestring
  stdPluginDraft = 'The file %s was created. It describes: %s' + sLineBreak +
    'Check the names and types, add the explanations, and copy it next to ' +
    'the plugin';
  stdPluginParameters = 'Usage:' + sLineBreak + 'ms /plugin list' +
    sLineBreak + 'ms /plugin commands <plugin> [<file>]' + sLineBreak +
    'For extensions, folders with scripts: ms /extension';

procedure Print(const AText: string);
begin
  Writeln(StrAnsiToOem(AnsiString(AText)));
end;

procedure ListPlugins;
var
  I: Integer;
begin
  for I := 0 to PluginHandler.Plugins.Count - 1 do
    Print(PluginHandler.Plugins[I].GetName + ' (' +
      PluginHandler.Plugins[I].Filename + ')');
end;

// Descriptions for the commands of a DLL
procedure CreateDraft(const APlugin, ATarget: string);
var
  Filename: string;
  Names: TArray<string>;
begin
  Filename := SaveCommandDraft(APlugin, ATarget, Names);
  Print(Format(stdPluginDraft, [Filename, string.Join(', ', Names)]));
end;

function RunPluginCommand: Integer;
var
  IsList: Boolean;
begin
  Result := 0;
  IsList := SameText(ParamStr(2), 'list') and (ParamCount = 2);
  if not IsList and not(SameText(ParamStr(2), 'commands') and
    (ParamCount in [3, 4])) then
  begin
    Print(stdPluginParameters);
    Exit(1);
  end;

  InitGlobals(mkCommandLine);
  try
    InitializeApplication;
    try
      if IsList then
        ListPlugins
      else
        CreateDraft(ParamStr(3), ParamStr(4));
    finally
      FinalizeApplication;
    end;
  finally
    FreeGlobals;
  end;
end;

end.
