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
  msPluginCatalog, msPluginInstall, msNewPlugin, msCommandDraft;

resourcestring
  stdPluginCreated = 'The plugin "%s" was created in %s';
  stdPluginDraft = 'The file %s was created. It describes: %s' + sLineBreak +
    'Check the names and types, add the explanations, and copy it next to ' +
    'the plugin';
  stdPluginNext = 'Test:  ms "%0:s\test\test.ms"' + sLineBreak +
    'Check: ms /plugin check "%0:s"' + sLineBreak +
    'Use:   use "%0:s"' + sLineBreak +
    'Or copy the folder to %1:s';
  stdPluginNone = 'No plugins are installed. Possible folders:';
  stdPluginUnknown = 'There is no folder "%0:s", and no plugin "%0:s" is ' +
    'installed';
  stdPluginNoText = '%s: warning: there is no description';
  stdPluginNoInputText = '%s: warning: "%s" has no description';
  stdPluginNoFile = '%s(%d): The file "%s" does not exist';
  stdPluginParameters = 'Usage:' + sLineBreak +
    'ms /plugin new <folder> [/python | /powershell]' + sLineBreak +
    'ms /plugin check <folder | name>' + sLineBreak + 'ms /plugin list' +
    sLineBreak + 'ms /plugin commands <plugin with a DLL> [<file>]' +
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
  stdPluginLanguages = 'Languages: en, %s';
  stdPluginNeeds = 'Needs: %s';
  stdPluginForce = 'Add /force to do it anyway. The changes will be lost';

procedure Print(const AText: string);
begin
  Writeln(StrAnsiToOem(AnsiString(AText)));
end;

procedure NewPlugin(const AFolder: string; AIsPython: Boolean);
var
  Folder: string;
begin
  Folder := CreatePlugin(AFolder, AIsPython);
  Print(Format(stdPluginCreated, [ExtractFileName(Folder), Folder]));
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
  M: TMissingFile;
begin
  Result := True;
  for M in FindMissingFiles(AFilename) do
  begin
    Print(Format(stdPluginNoFile, [AFilename, M.Line, M.Filename]));
    Result := False;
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
  Warnings: TArray<string>;
  S: string;
  I: Integer;
begin
  Plugin := LoadPluginFolder(FindFolder(AName));
  Result := Plugin.Errors.Count = 0;
  for I := 0 to Plugin.Errors.Count - 1 do
    Print(Plugin.Errors.ValueFromIndex[I]);
  for S in CheckLanguages(Plugin, Warnings) do
  begin
    Print(S);
    Result := False;
  end;
  for S in Warnings do
    Print(S);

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
    if Entry.Languages <> nil then
      Print('  ' + Format(stdPluginLanguages, [string.Join(', ',
        Entry.Languages)]));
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

// Descriptions for the commands of a DLL
procedure CreateDraft(const APlugin, ATarget: string);
var
  Filename: string;
  Names: TArray<string>;
begin
  InitGlobals(mkCommandLine);
  try
    InitializeApplication;
    try
      Filename := SaveCommandDraft(APlugin, ATarget, Names);
    finally
      FinalizeApplication;
    end;
  finally
    FreeGlobals;
  end;
  Print(Format(stdPluginDraft, [Filename, string.Join(', ', Names)]));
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
  else if SameText(Command, 'commands') and (ParamCount in [3, 4]) then
    CreateDraft(ParamStr(3), ParamStr(4))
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
