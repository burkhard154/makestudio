(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Creates a plugin without a DLL: a working example which can be changed
-----------------------------------------------------------------------------*)

unit msNewPlugin;

interface

// The last part of AFolder is the name of the plugin. Returns the full path
function CreatePlugin(const AFolder: string; AIsPython: Boolean): string;
// Script which uses the new command and checks its result
function PluginTestFile(const AFolder: string): string;
// Script of the new command
function PluginCommandFile(const AFolder: string): string;
// Its description was not changed yet
function HasExampleText(const AFolder: string): Boolean;

implementation

uses
  System.SysUtils, System.StrUtils, System.IOUtils, msScriptFormat,
  msPluginFolders;

resourcestring
  stdNewPluginExists = 'The folder "%s" already exists';
  stdNewPluginUsed = 'A plugin with the name "%s" is already installed';

const
  CommandName = 'count-lines';
  ExampleText = 'Counts the lines of a text file';

// The names of the command and of the plugin are
// inserted with Format, except into the code
const
  CommandFile = 'makestudio 5'#13#10 +
    #13#10 +
    'description "' + ExampleText + '"'#13#10 +
    'input FILE'#13#10 +
    '  description: "Text file"'#13#10 +
    '  type: file'#13#10 +
    'input SKIP_EMPTY = false'#13#10 +
    '  description: "Do not count empty lines"'#13#10 +
    'result LINES'#13#10 +
    '  description: "Number of lines"'#13#10 +
    #13#10 +
    '%0:s-file "count-lines.%1:s"'#13#10 +
    '  inputs: ['#13#10 +
    '    "FILE" -> "%%FILE%%"'#13#10 +
    '    "SKIP_EMPTY" -> "%%SKIP_EMPTY%%"'#13#10 +
    '  ]'#13#10 +
    '  results: ["LINES" -> "LINES"]'#13#10;

  TestFile = 'makestudio 5'#13#10 +
    #13#10 +
    '# Start it with: ms test.ms'#13#10 +
    'use ".."'#13#10 +
    #13#10 +
    '%0:s.count-lines "lines.txt"'#13#10 +
    '  skip-empty: true'#13#10 +
    '  result: LINES'#13#10 +
    'if LINES <> "2"'#13#10 +
    '  raise "2 lines are expected instead of %%LINES%%"'#13#10 +
    'end'#13#10;

  ReadmeFile = '# %0:s'#13#10 +
    #13#10 +
    'Plugin for Make Studio. Every script (`*.ms`) in this folder is a command:'#13#10 +
    #13#10 +
    '```'#13#10 +
    'use "path\%0:s"'#13#10 +
    #13#10 +
    '%0:s.count-lines "readme.txt"'#13#10 +
    '  skip-empty: true'#13#10 +
    '  result: LINES'#13#10 +
    '```'#13#10 +
    #13#10 +
    '`use` is not needed if the folder is installed in `%%APPDATA%%\MakeStudio\plugins`.'#13#10 +
    #13#10 +
    '- Test: `ms test\test.ms`'#13#10 +
    '- Check: `ms /plugin check .`'#13#10 +
    '- Guide: https://github.com/burkhard154/makestudio/blob/master/doc/plugins.md'#13#10;

  PowerShellFile = '# The inputs are variables which begin with MS_'#13#10 +
    '$lines = @([IO.File]::ReadAllLines($env:MS_FILE))'#13#10 +
    'if ($env:MS_SKIP_EMPTY -eq ''true'') {'#13#10 +
    '  $lines = @($lines | Where-Object { $_.Trim() })'#13#10 +
    '}'#13#10 +
    'Write-Output "$($lines.Count) lines"'#13#10 +
    #13#10 +
    '# The results are written to the file MS_RESULTS as JSON'#13#10 +
    '@{ LINES = $lines.Count } | ConvertTo-Json | Set-Content $env:MS_RESULTS'#13#10;

  PythonFile = 'import json'#13#10 +
    'import os'#13#10 +
    #13#10 +
    '# The inputs are variables which begin with MS_'#13#10 +
    'with open(os.environ["MS_FILE"], encoding="utf-8") as file:'#13#10 +
    '    lines = file.read().splitlines()'#13#10 +
    'if os.environ["MS_SKIP_EMPTY"].lower() == "true":'#13#10 +
    '    lines = [line for line in lines if line.strip()]'#13#10 +
    'print(len(lines), "lines")'#13#10 +
    #13#10 +
    '# The results are written to the file MS_RESULTS as JSON'#13#10 +
    'with open(os.environ["MS_RESULTS"], "w", encoding="utf-8") as file:'#13#10 +
    '    json.dump({"LINES": len(lines)}, file)'#13#10;

  LinesFile = 'one'#13#10#13#10'two'#13#10;

function PluginTestFile(const AFolder: string): string;
begin
  Result := AFolder + '\test\test.ms';
end;

function PluginCommandFile(const AFolder: string): string;
begin
  Result := AFolder + '\' + CommandName + ScriptFileExt;
end;

function HasExampleText(const AFolder: string): Boolean;
begin
  Result := not FileExists(PluginCommandFile(AFolder)) or
    TFile.ReadAllText(PluginCommandFile(AFolder)).Contains('description "' +
    ExampleText + '"');
end;

function CreatePlugin(const AFolder: string; AIsPython: Boolean): string;
var
  Name, Extension, Language: string;
  Plugin: TPluginFolder;
begin
  Result := ExcludeTrailingPathDelimiter(ExpandFileName(AFolder));
  Name := ExtractFileName(Result);
  CheckPluginName(Name);
  if DirectoryExists(Result) or FileExists(Result) then
    raise Exception.CreateFmt(stdNewPluginExists, [Result]);
  // only one of two installed plugins with the same name can be used
  if SameText(ExtractFileDir(Result), UserPluginsFolder) then
    for Plugin in GetInstalledPlugins do
      if SameText(Plugin.Name, Name) then
        raise Exception.CreateFmt(stdNewPluginUsed, [Name]);
  if not ForceDirectories(Result + '\test') then
    RaiseLastOSError;
  Extension := IfThen(AIsPython, 'py', 'ps1');
  Language := IfThen(AIsPython, 'python', 'powershell');
  SaveScriptText(Format(CommandFile, [Language, Extension]),
    PluginCommandFile(Result));
  SaveScriptText(IfThen(AIsPython, PythonFile, PowerShellFile),
    Result + '\' + CommandName + '.' + Extension);
  SaveScriptText(Format(ReadmeFile, [Name]), Result + '\README.md');
  SaveScriptText(Format(TestFile, [Name]), PluginTestFile(Result));
  SaveScriptText(LinesFile, Result + '\test\lines.txt');
end;

end.
