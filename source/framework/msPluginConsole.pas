(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Command line "ms /plugin": creates, checks and lists plugins without a DLL
-----------------------------------------------------------------------------*)

unit msPluginConsole;

interface

// Evaluates the parameters. Returns the exit code
function RunPluginCommand: Integer;

implementation

uses
  System.SysUtils, System.StrUtils, JclAnsiStrings, makestudio_TLB, msGlobals, msProgram,
  msUtils, msInputs, msScriptFormat, msPluginFolders, msDescribe,
  msPluginCatalog, msPluginInstall;

resourcestring
  stdPluginCreated = 'The plugin "%s" was created in %s';
  stdPluginNext = 'Test:  ms "%0:s\test\test.ms"' + sLineBreak +
    'Check: ms /plugin check "%0:s"' + sLineBreak +
    'Use:   use "%0:s"' + sLineBreak +
    'Or copy the folder to %1:s';
  stdPluginExists = 'The folder "%s" already exists';
  stdPluginNone = 'No plugins are installed. Possible folders:';
  stdPluginUnknown = 'There is no folder "%0:s", and no plugin "%0:s" is ' +
    'installed';
  stdPluginNoText = '%s: warning: there is no description';
  stdPluginNoInputText = '%s: warning: "%s" has no description';
  stdPluginNoFile = '%s(%d): The file "%s" does not exist';
  stdPluginParameters = 'Usage:' + sLineBreak +
    'ms /plugin new <folder> [/python | /powershell]' + sLineBreak +
    'ms /plugin check <folder | name>' + sLineBreak + 'ms /plugin list' +
    sLineBreak + 'ms /plugin search [<text>]' + sLineBreak +
    'ms /plugin install <name> [/force]' + sLineBreak +
    'ms /plugin update [<name>] [/force]' + sLineBreak +
    'ms /plugin remove <name> [/force]' + sLineBreak +
    'ms /plugin catalog [<address> | <folder> | default]';
  stdPluginNotFound = 'The catalog does not contain a plugin "%s"';
  stdPluginNoMatch = 'No plugin matches';
  stdPluginInstalled = 'The plugin "%s" %s was installed in %s';
  stdPluginRemoved = 'The plugin "%s" was removed';
  stdPluginIsInstalled = 'The plugin "%s" %s is already installed';
  stdPluginUpToDate = 'All plugins are up to date';
  stdPluginStateInstalled = 'installed';
  stdPluginStateIncluded = 'included';
  stdPluginStateUpdate = '%s installed';
  stdPluginNeeds = 'Needs: %s';
  stdPluginForce = 'Add /force to do it anyway. The changes will be lost';

// Files of a new plugin. The names of the command and of the plugin are
// inserted with Format, except into the code
const
  CommandFile = 'makestudio 5'#13#10 +
    #13#10 +
    'description "Counts the lines of a text file"'#13#10 +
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

procedure Print(const AText: string);
begin
  Writeln(StrAnsiToOem(AnsiString(AText)));
end;

procedure NewPlugin(const AFolder: string; AIsPython: Boolean);
var
  Folder, Name, Extension, Language: string;
begin
  Folder := ExcludeTrailingPathDelimiter(ExpandFileName(AFolder));
  Name := ExtractFileName(Folder);
  CheckPluginName(Name);
  if DirectoryExists(Folder) or FileExists(Folder) then
    raise Exception.CreateFmt(stdPluginExists, [Folder]);
  if not ForceDirectories(Folder + '\test') then
    RaiseLastOSError;
  Extension := IfThen(AIsPython, 'py', 'ps1');
  Language := IfThen(AIsPython, 'python', 'powershell');
  SaveScriptText(Format(CommandFile, [Language, Extension]),
    Folder + '\count-lines.ms');
  SaveScriptText(IfThen(AIsPython, PythonFile, PowerShellFile),
    Folder + '\count-lines.' + Extension);
  SaveScriptText(Format(ReadmeFile, [Name]), Folder + '\README.md');
  SaveScriptText(Format(TestFile, [Name]), Folder + '\test\test.ms');
  SaveScriptText(LinesFile, Folder + '\test\lines.txt');
  Print(Format(stdPluginCreated, [Name, Folder]));
  Print(Format(stdPluginNext, [AFolder, UserPluginsFolder]));
end;

function FindFolder(const AName: string): string;
var
  Plugin: TPluginFolder;
begin
  if DirectoryExists(AName) then
    Exit(ExpandFileName(AName));
  for Plugin in GetInstalledPlugins do
    if SameText(Plugin.Name, AName) then
      Exit(Plugin.Folder);
  raise Exception.CreateFmt(stdPluginUnknown, [AName]);
end;

// Files which are started by the script
function CheckFiles(const AFilename: string): Boolean;
var
  Script: TScriptProgram;
  Command: TScriptCommand;
  Path: string;
begin
  Result := True;
  Script := TScriptProgram.Create;
  try
    LoadScriptFile(Script, AFilename);
    for Command in Script do
      if not Command.Disabled and MatchText(Command.Identifier,
        ['command.pythonfile', 'command.powershellfile', 'command.run',
        'block.include', 'jvcsutils.batchmodule']) and
        (Command.FindParam('Filename', Path) or
        Command.FindParam('BatchFile', Path)) and not Path.Contains('%') and
        not FileExists(Path) then
      begin
        Print(Format(stdPluginNoFile, [AFilename, Command.Line, Path]));
        Result := False;
      end;
  finally
    Script.Free;
  end;
end;

// Only warnings, the plugin works without them
procedure CheckTexts(APlugin: TPluginDescription);
var
  D: TInputDescription;
begin
  if APlugin.Text = '' then
    Print(Format(stdPluginNoText, [APlugin.Filename]));
  for D in APlugin.Items do
    if D.Description = '' then
      Print(Format(stdPluginNoInputText, [APlugin.Filename, D.Name]));
end;

function CheckPlugin(const AName: string): Boolean;
var
  Plugin: TPluginFolder;
  Command: TCommandDescription;
  I: Integer;
begin
  Plugin := LoadPluginFolder(FindFolder(AName));
  Result := Plugin.Errors.Count = 0;
  for I := 0 to Plugin.Errors.Count - 1 do
    Print(Plugin.Errors.ValueFromIndex[I]);

  // the commands of the scripts can also be part of a DLL
  InitGlobals(mkCommandLine);
  try
    InitializeApplication;
    for Command in Plugin.Commands do
    begin
      if not Programhandler.LoadFromFile(TPluginDescription(Command).Filename)
        or not Programhandler.CheckSyntax then
      begin
        Print(DescribeError(Programhandler));
        Result := False;
        Continue;
      end;
      if not CheckFiles(TPluginDescription(Command).Filename) then
        Result := False
      else
        Print(Command.Name + ': ok');
      CheckTexts(TPluginDescription(Command));
    end;
    FinalizeApplication;
  finally
    FreeGlobals;
  end;
end;

{ Catalog }

procedure SearchPlugins(const AText: string);
var
  Entry: TCatalogEntry;
  Plugin: TInstalledPlugin;
  State: string;
  Count: Integer;
begin
  Count := 0;
  for Entry in LoadCatalog(GetCatalogAddress).Entries do
  begin
    if not Entry.Matches(AText) then
      Continue;
    Inc(Count);
    State := '';
    if FindInstalledPlugin(Entry.Name, Plugin) then
      if Plugin.Origin = poIncluded then
        State := ' (' + stdPluginStateIncluded + ')'
      else if IsUpdate(Plugin, Entry) then
        State := ' (' + Format(stdPluginStateUpdate, [Plugin.Version]) + ')'
      else
        State := ' (' + stdPluginStateInstalled + ')';
    Print(Entry.Name + ' ' + Entry.Version + State);
    if Entry.Description <> '' then
      Print('  ' + Entry.Description);
    if Entry.Needs <> '' then
      Print('  ' + Format(stdPluginNeeds, [Entry.Needs]));
  end;
  if Count = 0 then
    Print(stdPluginNoMatch);
end;

procedure InstallEntry(const ACatalog: TCatalog; const AEntry: TCatalogEntry;
  AForce: Boolean);
begin
  InstallPlugin(ACatalog, AEntry, LoadPackage(ACatalog, AEntry), AForce);
  Print(Format(stdPluginInstalled, [AEntry.Name, AEntry.Version,
    UserPluginsFolder + '\' + AEntry.Name]));
end;

// AMustExist: "update" with a name
procedure InstallByName(const AName: string; AForce, AMustExist: Boolean);
var
  Catalog: TCatalog;
  Entry: TCatalogEntry;
  Plugin: TInstalledPlugin;
begin
  if not FindInstalledPlugin(AName, Plugin) then
  begin
    if AMustExist then
      raise EPluginError.CreateFmt(stdInstallUnknown, [AName]);
  end
  else
    CheckOrigin(Plugin); // an error even without the catalog
  Catalog := LoadCatalog(GetCatalogAddress);
  if not Catalog.Find(AName, Entry) then
    raise Exception.CreateFmt(stdPluginNotFound, [AName]);
  // /force also repairs changed files
  if (Plugin.Name <> '') and not IsUpdate(Plugin, Entry) and not AForce then
    Print(Format(stdPluginIsInstalled, [Plugin.Name, Plugin.Version]))
  else
    InstallEntry(Catalog, Entry, AForce);
end;

// An error does not prevent the update of the others
function UpdatePlugins(AForce: Boolean): Boolean;
var
  Catalog: TCatalog;
  Entry: TCatalogEntry;
  Plugin: TInstalledPlugin;
  Count: Integer;
begin
  Result := True;
  Count := 0;
  Catalog := LoadCatalog(GetCatalogAddress);
  for Plugin in ListInstalledPlugins do
    if Catalog.Find(Plugin.Name, Entry) and IsUpdate(Plugin, Entry) then
    begin
      Inc(Count);
      try
        InstallEntry(Catalog, Entry, AForce);
      except
        on E: Exception do
        begin
          Print(E.Message);
          if E is EPluginChanged then
            Print(stdPluginForce);
          Result := False;
        end;
      end;
    end;
  if Count = 0 then
    Print(stdPluginUpToDate);
end;

procedure SetCatalog(const AAddress: string);
begin
  if SameText(AAddress, 'default') then
    SetCatalogAddress('')
  else
  begin
    // an address which cannot be read is not saved
    LoadCatalog(AAddress);
    SetCatalogAddress(AAddress);
  end;
end;

procedure ListPlugins;
var
  Installed: TInstalledPlugin;
  Plugin: TPluginFolder;
  Command: TCommandDescription;
  S: string;
begin
  if GetInstalledPlugins = nil then
  begin
    Print(stdPluginNone);
    Print('  ' + UserPluginsFolder);
    Print('  ' + ProgramPluginsFolder);
  end;
  for Plugin in GetInstalledPlugins do
  begin
    S := Plugin.Name;
    for Installed in ListInstalledPlugins do
      if SameText(Installed.Folder, Plugin.Folder) and
        (Installed.Version <> '') then
        S := S + ' ' + Installed.Version;
    Print(S + ' (' + Plugin.Folder + ')');
    for Command in Plugin.Commands do
    begin
      S := TPluginDescription(Command).Text;
      if S <> '' then
        S := ': ' + S.Replace(#13, '').Replace(#10, ' ');
      Print('  ' + Command.Name + S);
    end;
  end;
  for S in GetInstalledErrors do
    Print(S);
end;

function ShowParameters: Integer;
begin
  Print(stdPluginParameters);
  Result := 1;
end;

function RunPluginCommand: Integer;
var
  Command, Name: string;
  Count: Integer;
  IsForced: Boolean;
begin
  Result := 0;
  // search, install, update, remove, catalog: one text, and /force at the end
  Count := ParamCount;
  IsForced := (Count > 2) and SameText(ParamStr(Count), '/force');
  if IsForced then
    Dec(Count);
  Name := '';
  if Count = 3 then
    Name := ParamStr(3);
  Command := ParamStr(2);
  if SameText(Command, 'new') and not ParamStr(3).StartsWith('/') and
    ((ParamCount = 3) or (ParamCount = 4) and MatchText(ParamStr(4),
    ['/python', '/powershell'])) then
    NewPlugin(ParamStr(3), SameText(ParamStr(4), '/python'))
  else if SameText(Command, 'check') and (ParamCount = 3) then
    Result := Ord(not CheckPlugin(ParamStr(3)))
  else if SameText(Command, 'list') and (ParamCount = 2) then
    ListPlugins
  else if SameText(Command, 'search') and (Count <= 3) and not IsForced then
    SearchPlugins(Name)
  else if (Count > 3) or Name.StartsWith('/') then
    Result := ShowParameters
  else
    try
      if SameText(Command, 'install') and (Name <> '') then
        InstallByName(Name, IsForced, False)
      else if SameText(Command, 'update') and (Name <> '') then
        InstallByName(Name, IsForced, True)
      else if SameText(Command, 'update') then
        Result := Ord(not UpdatePlugins(IsForced))
      else if SameText(Command, 'remove') and (Name <> '') then
      begin
        RemovePlugin(Name, IsForced);
        Print(Format(stdPluginRemoved, [Name]));
      end
      else if SameText(Command, 'catalog') and not IsForced then
      begin
        if Name <> '' then
          SetCatalog(Name);
        Print(GetCatalogAddress);
      end
      else
        Result := ShowParameters;
    except
      on E: EPluginChanged do
      begin
        Print(E.Message);
        Print(stdPluginForce);
        Result := 1;
      end;
    end;
end;

end.
