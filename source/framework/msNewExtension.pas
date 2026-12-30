(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Creates an extension without a DLL: a working example which can be changed
-----------------------------------------------------------------------------*)

unit msNewExtension;

interface

// The last part of AFolder is the name of the extension. Returns the full path
function CreateExtension(const AFolder: string; AIsPython: Boolean): string;
// Script which uses the new command and checks its result
function ExtensionTestFile(const AFolder: string): string;
// Script of the new command
function ExtensionCommandFile(const AFolder: string): string;
// Its description was not changed yet
function HasExampleText(const AFolder: string): Boolean;

implementation

uses
  System.SysUtils, System.StrUtils, System.IOUtils, msScriptFormat,
  msExtensions;

resourcestring
  stdNewExtensionExists = 'The folder "%s" already exists';
  stdNewExtensionUsed = 'An extension with the name "%s" is already installed';

const
  CommandName = 'count-lines';
  ExampleText = 'Counts the lines of a text file';

// The names of the command and of the extension are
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

  // is shown in the help of Make Studio
  HelpFile = '<!DOCTYPE html>'#13#10 +
    '<html lang="en">'#13#10 +
    '<head>'#13#10 +
    '<meta charset="utf-8">'#13#10 +
    '<title>%0:s</title>'#13#10 +
    '</head>'#13#10 +
    '<body>'#13#10 +
    '<h1>%0:s</h1>'#13#10 +
    '<p>Counts the lines of text files.</p>'#13#10 +
    '<pre>%0:s.count-lines "readme.txt"'#13#10 +
    '  skip-empty: true'#13#10 +
    '  result: LINES</pre>'#13#10 +
    '<p>The settings of the commands are added to this page automatically.</p>'#13#10 +
    '</body>'#13#10 +
    '</html>'#13#10;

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

function ExtensionTestFile(const AFolder: string): string;
begin
  Result := AFolder + '\test\test.ms';
end;

function ExtensionCommandFile(const AFolder: string): string;
begin
  Result := AFolder + '\' + CommandName + ScriptFileExt;
end;

function HasExampleText(const AFolder: string): Boolean;
begin
  Result := not FileExists(ExtensionCommandFile(AFolder)) or
    TFile.ReadAllText(ExtensionCommandFile(AFolder)).Contains('description "' +
    ExampleText + '"');
end;

function CreateExtension(const AFolder: string; AIsPython: Boolean): string;
var
  Name, FileType, Language: string;
  Extension: TExtensionFolder;
begin
  Result := ExcludeTrailingPathDelimiter(ExpandFileName(AFolder));
  Name := ExtractFileName(Result);
  CheckExtensionName(Name);
  if DirectoryExists(Result) or FileExists(Result) then
    raise Exception.CreateFmt(stdNewExtensionExists, [Result]);
  // only one of two installed extensions with the same name can be used
  if SameText(ExtractFileDir(Result), UserExtensionsFolder) then
    for Extension in GetInstalledExtensions do
      if SameText(Extension.Name, Name) then
        raise Exception.CreateFmt(stdNewExtensionUsed, [Name]);
  if not ForceDirectories(Result + '\test') then
    RaiseLastOSError;
  FileType := IfThen(AIsPython, 'py', 'ps1');
  Language := IfThen(AIsPython, 'python', 'powershell');
  SaveScriptText(Format(CommandFile, [Language, FileType]),
    ExtensionCommandFile(Result));
  SaveScriptText(IfThen(AIsPython, PythonFile, PowerShellFile),
    Result + '\' + CommandName + '.' + FileType);
  ForceDirectories(Result + '\help\en');
  SaveScriptText(Format(HelpFile, [Name]), Result + '\help\en\index.html');
  SaveScriptText(Format(TestFile, [Name]), ExtensionTestFile(Result));
  SaveScriptText(LinesFile, Result + '\test\lines.txt');
end;

end.
