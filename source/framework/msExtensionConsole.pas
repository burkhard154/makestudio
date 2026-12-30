(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Command line "ms /extension": creates, checks and lists extensions without a DLL
-----------------------------------------------------------------------------*)

unit msExtensionConsole;

interface

// Evaluates the parameters. Returns the exit code
function RunExtensionCommand: Integer;

implementation

uses
  System.SysUtils, System.StrUtils, JclAnsiStrings, makestudio_TLB, msGlobals, msProgram,
  msUtils, msInputs, msScriptFormat, msExtensions, msDescribe,
  msExtensionCatalog, msExtensionInstall, msNewExtension;

resourcestring
  stdExtensionCreated = 'The extension "%s" was created in %s';
  stdExtensionNext = 'Test:  ms "%0:s\test\test.ms"' + sLineBreak +
    'Check: ms /extension check "%0:s"' + sLineBreak +
    'Use:   use "%0:s"' + sLineBreak +
    'Or copy the folder to %1:s';
  stdExtensionNone = 'No extensions are installed. Possible folders:';
  stdExtensionUnknown = 'There is no folder "%0:s", and no extension "%0:s" is ' +
    'installed';
  stdExtensionNoText = '%s: warning: there is no description';
  stdExtensionNoInputText = '%s: warning: "%s" has no description';
  stdExtensionNoFile = '%s(%d): The file "%s" does not exist';
  stdExtensionParameters = 'Usage:' + sLineBreak +
    'ms /extension new <folder> [/python | /powershell]' + sLineBreak +
    'ms /extension check <folder | name>' + sLineBreak + 'ms /extension list' +
    sLineBreak + 'ms /extension search [<text>]' + sLineBreak +
    'ms /extension install <name> [/force]' + sLineBreak +
    'ms /extension update [<name>] [/force]' + sLineBreak +
    'ms /extension remove <name> [/force]' + sLineBreak +
    'ms /extension catalog [<address> | <folder> | default]';
  stdExtensionNotFound = 'The catalog does not contain an extension "%s"';
  stdExtensionNoMatch = 'No extension matches';
  stdExtensionInstalled = 'The extension "%s" %s was installed in %s';
  stdExtensionRemoved = 'The extension "%s" was removed';
  stdExtensionIsInstalled = 'The extension "%s" %s is already installed';
  stdExtensionUpToDate = 'All extensions are up to date';
  stdExtensionStateInstalled = 'installed';
  stdExtensionStateIncluded = 'included';
  stdExtensionStateUpdate = '%s installed';
  stdExtensionLanguages = 'Languages: en, %s';
  stdExtensionNeeds = 'Needs: %s';
  stdExtensionForce = 'Add /force to do it anyway. The changes will be lost';

procedure Print(const AText: string);
begin
  Writeln(StrAnsiToOem(AnsiString(AText)));
end;

procedure NewExtension(const AFolder: string; AIsPython: Boolean);
var
  Folder: string;
begin
  Folder := CreateExtension(AFolder, AIsPython);
  Print(Format(stdExtensionCreated, [ExtractFileName(Folder), Folder]));
  Print(Format(stdExtensionNext, [AFolder, UserExtensionsFolder]));
end;

function FindFolder(const AName: string): string;
var
  Extension: TExtensionFolder;
begin
  if DirectoryExists(AName) then
    Exit(ExpandFileName(AName));
  for Extension in GetInstalledExtensions do
    if SameText(Extension.Name, AName) then
      Exit(Extension.Folder);
  raise Exception.CreateFmt(stdExtensionUnknown, [AName]);
end;

// Files which are started by the script
function CheckFiles(const AFilename: string): Boolean;
var
  M: TMissingFile;
begin
  Result := True;
  for M in FindMissingFiles(AFilename) do
  begin
    Print(Format(stdExtensionNoFile, [AFilename, M.Line, M.Filename]));
    Result := False;
  end;
end;

// Only warnings, the extension works without them
procedure CheckTexts(AExtension: TExtensionDescription);
var
  D: TInputDescription;
begin
  if AExtension.Text = '' then
    Print(Format(stdExtensionNoText, [AExtension.Filename]));
  for D in AExtension.Items do
    if D.Description = '' then
      Print(Format(stdExtensionNoInputText, [AExtension.Filename, D.Name]));
end;

function CheckExtension(const AName: string): Boolean;
var
  Extension: TExtensionFolder;
  Command: TCommandDescription;
  Warnings: TArray<string>;
  S: string;
  I: Integer;
begin
  Extension := LoadExtensionFolder(FindFolder(AName));
  Result := Extension.Errors.Count = 0;
  for I := 0 to Extension.Errors.Count - 1 do
    Print(Extension.Errors.ValueFromIndex[I]);
  for S in CheckLanguages(Extension, Warnings) do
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
    for Command in Extension.Commands do
    begin
      if not Programhandler.LoadFromFile(TExtensionDescription(Command).Filename)
        or not Programhandler.CheckSyntax then
      begin
        Print(DescribeError(Programhandler));
        Result := False;
        Continue;
      end;
      if not CheckFiles(TExtensionDescription(Command).Filename) then
        Result := False
      else
        Print(Command.Name + ': ok');
      CheckTexts(TExtensionDescription(Command));
    end;
    FinalizeApplication;
  finally
    FreeGlobals;
  end;
end;

{ Catalog }

procedure SearchExtensions(const AText: string);
var
  Entry: TCatalogEntry;
  Extension: TInstalledExtension;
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
    if FindInstalledExtension(Entry.Name, Extension) then
      if Extension.Origin = poIncluded then
        State := ' (' + stdExtensionStateIncluded + ')'
      else if IsUpdate(Extension, Entry) then
        State := ' (' + Format(stdExtensionStateUpdate, [Extension.Version]) + ')'
      else
        State := ' (' + stdExtensionStateInstalled + ')';
    Print(Entry.Name + ' ' + Entry.Version + State);
    if Entry.Description <> '' then
      Print('  ' + Entry.Description);
    if Entry.Needs <> '' then
      Print('  ' + Format(stdExtensionNeeds, [Entry.Needs]));
    if Entry.Languages <> nil then
      Print('  ' + Format(stdExtensionLanguages, [string.Join(', ',
        Entry.Languages)]));
  end;
  if Count = 0 then
    Print(stdExtensionNoMatch);
end;

procedure InstallEntry(const ACatalog: TCatalog; const AEntry: TCatalogEntry;
  AForce: Boolean);
begin
  InstallExtension(ACatalog, AEntry, LoadPackage(ACatalog, AEntry), AForce);
  Print(Format(stdExtensionInstalled, [AEntry.Name, AEntry.Version,
    UserExtensionsFolder + '\' + AEntry.Name]));
end;

// AMustExist: "update" with a name
procedure InstallByName(const AName: string; AForce, AMustExist: Boolean);
var
  Catalog: TCatalog;
  Entry: TCatalogEntry;
  Extension: TInstalledExtension;
begin
  if not FindInstalledExtension(AName, Extension) then
  begin
    if AMustExist then
      raise EExtensionError.CreateFmt(stdInstallUnknown, [AName]);
  end
  else
    CheckOrigin(Extension); // an error even without the catalog
  Catalog := LoadCatalog(GetCatalogAddress);
  if not Catalog.Find(AName, Entry) then
    raise Exception.CreateFmt(stdExtensionNotFound, [AName]);
  // /force also repairs changed files
  if (Extension.Name <> '') and not IsUpdate(Extension, Entry) and not AForce then
    Print(Format(stdExtensionIsInstalled, [Extension.Name, Extension.Version]))
  else
    InstallEntry(Catalog, Entry, AForce);
end;

// An error does not prevent the update of the others
function UpdateExtensions(AForce: Boolean): Boolean;
var
  Catalog: TCatalog;
  Entry: TCatalogEntry;
  Extension: TInstalledExtension;
  Count: Integer;
begin
  Result := True;
  Count := 0;
  Catalog := LoadCatalog(GetCatalogAddress);
  for Extension in ListInstalledExtensions do
    if Catalog.Find(Extension.Name, Entry) and IsUpdate(Extension, Entry) then
    begin
      Inc(Count);
      try
        InstallEntry(Catalog, Entry, AForce);
      except
        on E: Exception do
        begin
          Print(E.Message);
          if E is EExtensionChanged then
            Print(stdExtensionForce);
          Result := False;
        end;
      end;
    end;
  if Count = 0 then
    Print(stdExtensionUpToDate);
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

procedure ListExtensions;
var
  Installed: TInstalledExtension;
  Extension: TExtensionFolder;
  Command: TCommandDescription;
  S: string;
begin
  if GetInstalledExtensions = nil then
  begin
    Print(stdExtensionNone);
    Print('  ' + UserExtensionsFolder);
    Print('  ' + ProgramExtensionsFolder);
  end;
  for Extension in GetInstalledExtensions do
  begin
    S := Extension.Name;
    for Installed in ListInstalledExtensions do
      if SameText(Installed.Folder, Extension.Folder) and
        (Installed.Version <> '') then
        S := S + ' ' + Installed.Version;
    Print(S + ' (' + Extension.Folder + ')');
    for Command in Extension.Commands do
    begin
      S := TExtensionDescription(Command).Text;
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
  Print(stdExtensionParameters);
  Result := 1;
end;

function RunExtensionCommand: Integer;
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
    NewExtension(ParamStr(3), SameText(ParamStr(4), '/python'))
  else if SameText(Command, 'check') and (ParamCount = 3) then
    Result := Ord(not CheckExtension(ParamStr(3)))
  else if SameText(Command, 'list') and (ParamCount = 2) then
    ListExtensions
  else if SameText(Command, 'search') and (Count <= 3) and not IsForced then
    SearchExtensions(Name)
  else if (Count > 3) or Name.StartsWith('/') then
    Result := ShowParameters
  else
    try
      if SameText(Command, 'install') and (Name <> '') then
        InstallByName(Name, IsForced, False)
      else if SameText(Command, 'update') and (Name <> '') then
        InstallByName(Name, IsForced, True)
      else if SameText(Command, 'update') then
        Result := Ord(not UpdateExtensions(IsForced))
      else if SameText(Command, 'remove') and (Name <> '') then
      begin
        RemoveExtension(Name, IsForced);
        Print(Format(stdExtensionRemoved, [Name]));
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
      on E: EExtensionChanged do
      begin
        Print(E.Message);
        Print(stdExtensionForce);
        Result := 1;
      end;
    end;
end;

end.
