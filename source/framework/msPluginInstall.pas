(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Installs, updates and removes plugins without a DLL in the folder of the user.
Only folders with the file installed.json are changed, they come from a
catalog. It contains the checksums of the files, to notice own changes.
-----------------------------------------------------------------------------*)

unit msPluginInstall;

interface

uses
  System.SysUtils, msPluginCatalog;

type
  EPluginError = class(Exception);
  // Own changes would be lost, possible with AForce
  EPluginChanged = class(EPluginError);

  TPluginOrigin = (poIncluded, poCopied, poCatalog);

  TInstalledPlugin = record
    Name: string;
    Folder: string;
    Origin: TPluginOrigin;
    Version: string; // only poCatalog
  end;

// All folders, also incorrect ones, sorted by name
function ListInstalledPlugins: TArray<TInstalledPlugin>;
function FindInstalledPlugin(const AName: string;
  out APlugin: TInstalledPlugin): Boolean;
function IsUpdate(const APlugin: TInstalledPlugin;
  const AEntry: TCatalogEntry): Boolean;

// Raises an exception if it is not from a catalog
procedure CheckOrigin(const APlugin: TInstalledPlugin);

// Also replaces an older version. APackage is the result of LoadPackage
procedure InstallPlugin(const ACatalog: TCatalog; const AEntry: TCatalogEntry;
  const APackage: TBytes; AForce: Boolean);
procedure RemovePlugin(const AName: string; AForce: Boolean);

resourcestring
  stdInstallUnknown = 'The plugin "%s" is not installed';

implementation

uses
  System.Classes, System.StrUtils, System.JSON, System.Zip, System.IOUtils,
  System.Generics.Collections, System.Generics.Defaults, Windows,
  msScriptFormat, msPluginFolders;

resourcestring
  stdInstallIncluded = 'The plugin "%s" is part of Make Studio';
  stdInstallCopied = 'The folder %s was not installed from a catalog. ' +
    'Delete it yourself if you do not need it any more';
  stdInstallChanged = 'Files of the plugin "%s" were changed or added in %s:';
  stdInstallMore = '... and %d more';
  stdInstallZip = 'The package of the plugin "%s" is incorrect: %s';
  stdInstallZipName = 'The file name "%s" is not possible';
  stdInstallZipSize = 'It is too large';
  stdInstallScript = 'The plugin "%s" does not work with this version of ' +
    'Make Studio: %s';
  stdInstallMove = 'The folder %s cannot be changed. Is a file in it still ' +
    'in use? (%s)';

const
  RecordFile = 'installed.json';
  // Python creates them, they survive an update or can be deleted
  Environment = '.venv';
  PythonCache = '__pycache__';
  MaxFiles = 10000;
  MaxUnpackedSize = Int64(1024) * 1024 * 1024;

{ Files }

function IsLink(const AFolder: string): Boolean;
var
  Attributes: Cardinal;
begin
  Attributes := GetFileAttributes(PChar(AFolder));
  Result := (Attributes <> INVALID_FILE_ATTRIBUTES) and
    (Attributes and FILE_ATTRIBUTE_REPARSE_POINT <> 0);
end;

// Does not follow links into other folders
procedure DeleteTree(const AFolder: string);
var
  SR: TSearchRec;
  Path: string;
begin
  if not IsLink(AFolder) and (FindFirst(AFolder + '\*', faAnyFile, SR) = 0)
  then
    try
      repeat
        Path := AFolder + '\' + SR.Name;
        if (SR.Name = '.') or (SR.Name = '..') then
          Continue;
        if SR.Attr and faDirectory <> 0 then
          DeleteTree(Path)
        else
        begin
          SetFileAttributes(PChar(Path), FILE_ATTRIBUTE_NORMAL);
          DeleteFile(PChar(Path));
        end;
      until FindNext(SR) <> 0;
    finally
      System.SysUtils.FindClose(SR);
    end;
  RemoveDirectory(PChar(AFolder));
end;

// Relative names with "/", without the files which Python creates
procedure ListFiles(const AFolder, APrefix: string; AFiles: TStrings);
var
  SR: TSearchRec;
begin
  if FindFirst(AFolder + '\*', faAnyFile, SR) <> 0 then
    Exit;
  try
    repeat
      if (SR.Name = '.') or (SR.Name = '..') or SameText(SR.Name, PythonCache)
        or (APrefix = '') and MatchText(SR.Name, [Environment, RecordFile])
      then
        Continue;
      if (SR.Attr and faDirectory <> 0) and not IsLink(AFolder + '\' + SR.Name)
      then
        ListFiles(AFolder + '\' + SR.Name, APrefix + SR.Name + '/', AFiles)
      else
        AFiles.Add(APrefix + SR.Name);
    until FindNext(SR) <> 0;
  finally
    System.SysUtils.FindClose(SR);
  end;
end;

function FileHash(const AFilename: string): string;
begin
  Result := HashOf(TFile.ReadAllBytes(AFilename));
end;

procedure Move(const AFrom, ATo: string);
begin
  if not MoveFile(PChar(AFrom), PChar(ATo)) then
    raise EPluginError.CreateFmt(stdInstallMove,
      [AFrom, Trim(SysErrorMessage(GetLastError))]);
end;

{ installed.json }

function ReadRecord(const AFolder: string): TJSONObject;
var
  Value: TJSONValue;
begin
  Result := nil;
  if not FileExists(AFolder + '\' + RecordFile) then
    Exit;
  try
    Value := TJSONObject.ParseJSONValue(TFile.ReadAllText(AFolder + '\' +
      RecordFile, TEncoding.UTF8));
  except
    on Exception do
      Exit; // like a folder without the file
  end;
  if (Value is TJSONObject) and
    (TJSONObject(Value).Values['version'] is TJSONString) and
    IsVersion(TJSONObject(Value).Values['version'].Value) and
    (TJSONObject(Value).Values['files'] is TJSONObject) then
    Result := TJSONObject(Value)
  else
    Value.Free;
end;

procedure WriteRecord(const AFolder, ACatalog: string;
  const AEntry: TCatalogEntry);
var
  Root, Hashes: TJSONObject;
  Files: TStringList;
  Name: string;
begin
  Root := TJSONObject.Create;
  Files := TStringList.Create;
  try
    Root.AddPair('name', AEntry.Name);
    Root.AddPair('version', AEntry.Version);
    Root.AddPair('catalog', ACatalog);
    Root.AddPair('sha256', LowerCase(AEntry.Sha256));
    Hashes := TJSONObject.Create;
    Root.AddPair('files', Hashes);
    ListFiles(AFolder, '', Files);
    Files.Sort;
    for Name in Files do
      Hashes.AddPair(Name, FileHash(AFolder + '\' + Name.Replace('/', '\')));
    TFile.WriteAllBytes(AFolder + '\' + RecordFile,
      TEncoding.UTF8.GetBytes(Root.Format(2)));
  finally
    Files.Free;
    Root.Free;
  end;
end;

// Raises EPluginChanged with the names of the files
procedure CheckUnchanged(const AName, AFolder: string);
const
  MaxNames = 10;
var
  Root: TJSONObject;
  Hashes: TDictionary<string, string>;
  Pair: TJSONPair;
  Files, Changed: TStringList;
  Name, Hash, Text: string;
  I: Integer;
begin
  Root := ReadRecord(AFolder);
  Hashes := TDictionary<string, string>.Create;
  Files := TStringList.Create;
  Changed := TStringList.Create;
  try
    if Root <> nil then
      for Pair in TJSONObject(Root.Values['files']) do
        Hashes.AddOrSetValue(AnsiLowerCase(Pair.JsonString.Value),
          Pair.JsonValue.Value);
    ListFiles(AFolder, '', Files);
    // a deleted file is no loss
    for Name in Files do
      if not Hashes.TryGetValue(AnsiLowerCase(Name), Hash) or
        not SameText(FileHash(AFolder + '\' + Name.Replace('/', '\')), Hash)
      then
        Changed.Add(Name);
    if Changed.Count = 0 then
      Exit;
    Changed.Sort;
    Text := Format(stdInstallChanged, [AName, AFolder]);
    for I := 0 to Changed.Count - 1 do
      if I < MaxNames then
        Text := Text + sLineBreak + '  ' + Changed[I]
      else
      begin
        Text := Text + sLineBreak + '  ' +
          Format(stdInstallMore, [Changed.Count - I]);
        Break;
      end;
    raise EPluginChanged.Create(Text);
  finally
    Changed.Free;
    Files.Free;
    Hashes.Free;
    Root.Free;
  end;
end;

{ List }

procedure ReadFolder(const AFolder: string; AIsIncluded: Boolean;
  var AResult: TArray<TInstalledPlugin>);
var
  SR: TSearchRec;
  Plugin: TInstalledPlugin;
  Root: TJSONObject;
begin
  if FindFirst(AFolder + '\*', faDirectory, SR) <> 0 then
    Exit;
  try
    repeat
      if (SR.Attr and faDirectory = 0) or StartsStr('.', SR.Name) then
        Continue;
      Plugin := Default (TInstalledPlugin);
      Plugin.Name := SR.Name;
      Plugin.Folder := AFolder + '\' + SR.Name;
      Plugin.Origin := poIncluded;
      if not AIsIncluded then
      begin
        Plugin.Origin := poCopied;
        Root := ReadRecord(Plugin.Folder);
        if Root <> nil then
          try
            Plugin.Origin := poCatalog;
            Plugin.Version := Root.Values['version'].Value;
          finally
            Root.Free;
          end;
      end;
      AResult := AResult + [Plugin];
    until FindNext(SR) <> 0;
  finally
    System.SysUtils.FindClose(SR);
  end;
end;

function ListInstalledPlugins: TArray<TInstalledPlugin>;
begin
  Result := nil;
  ReadFolder(ProgramPluginsFolder, True, Result);
  ReadFolder(UserPluginsFolder, False, Result);
  TArray.Sort<TInstalledPlugin>(Result,
    TComparer<TInstalledPlugin>.Construct(
    function(const A, B: TInstalledPlugin): Integer
    begin
      Result := CompareText(A.Name, B.Name);
      if Result = 0 then
        Result := Ord(A.Origin) - Ord(B.Origin);
    end));
end;

function FindInstalledPlugin(const AName: string;
  out APlugin: TInstalledPlugin): Boolean;
var
  Plugin: TInstalledPlugin;
begin
  for Plugin in ListInstalledPlugins do
    if SameText(Plugin.Name, AName) then
    begin
      APlugin := Plugin;
      Exit(True);
    end;
  Result := False;
end;

function IsUpdate(const APlugin: TInstalledPlugin;
  const AEntry: TCatalogEntry): Boolean;
begin
  Result := (APlugin.Origin = poCatalog) and
    SameText(APlugin.Name, AEntry.Name) and
    (CompareVersions(AEntry.Version, APlugin.Version) > 0);
end;

{ Unpack }

procedure CheckZipName(const AName: string);
var
  Part, Base: string;
  C: Char;
  IsPossible: Boolean;
begin
  IsPossible := AName <> '';
  for Part in AName.Split(['/']) do
  begin
    // also excludes "." and "..", because Windows removes dots at the end
    IsPossible := IsPossible and (Part <> '') and not EndsStr('.', Part) and
      not EndsStr(' ', Part);
    for C in Part do
      IsPossible := IsPossible and (C >= ' ') and
        not CharInSet(C, ['\', ':', '*', '?', '"', '<', '>', '|']);
    Base := Trim(Part.Split(['.'])[0]);
    IsPossible := IsPossible and not MatchText(Base,
      ['con', 'prn', 'aux', 'nul']) and not((Length(Base) = 4) and
      (StartsText('com', Base) or StartsText('lpt', Base)));
  end;
  if not IsPossible or SameText(AName, RecordFile) or
    StartsText(Environment + '/', AName) then
    raise EPluginError.CreateFmt(stdInstallZipName, [AName]);
end;

procedure Unpack(const APackage: TBytes; const AFolder: string);
var
  Stream: TBytesStream;
  Zip: TZipFile;
  Source: TStream;
  Target: TFileStream;
  Header: TZipHeader;
  Size: Int64;
  I: Integer;
  Name: string;
begin
  Stream := TBytesStream.Create(APackage);
  Zip := TZipFile.Create;
  try
    Zip.Open(Stream, zmRead);
    if Zip.FileCount > MaxFiles then
      raise EPluginError.Create(stdInstallZipSize);
    Size := 0;
    for I := 0 to Zip.FileCount - 1 do
    begin
      Name := Zip.FileName[I];
      CheckZipName(Name.TrimRight(['/']));
      Inc(Size, Zip.FileInfo[I].UncompressedSize);
      if Size > MaxUnpackedSize then
        raise EPluginError.Create(stdInstallZipSize);
      if EndsStr('/', Name) then
        Continue;
      Name := AFolder + '\' + Name.Replace('/', '\');
      if FileExists(Name) then
        raise EPluginError.CreateFmt(stdInstallZipName, [Zip.FileName[I]]);
      ForceDirectories(ExtractFileDir(Name));
      Zip.Read(I, Source, Header);
      try
        // with the current time, so a changed file is always noticed
        Target := TFileStream.Create(Name, fmCreate);
        try
          Target.CopyFrom(Source, 0);
        finally
          Target.Free;
        end;
      finally
        Source.Free;
      end;
    end;
  finally
    Zip.Free;
    Stream.Free;
  end;
end;

{ Install }

procedure CheckOrigin(const APlugin: TInstalledPlugin);
begin
  case APlugin.Origin of
    poIncluded:
      raise EPluginError.CreateFmt(stdInstallIncluded, [APlugin.Name]);
    poCopied:
      raise EPluginError.CreateFmt(stdInstallCopied, [APlugin.Folder]);
  end;
end;

// Left if a file was in use
procedure DeleteOldFolders;
var
  SR: TSearchRec;
begin
  if FindFirst(UserPluginsFolder + '\.old-*', faDirectory, SR) = 0 then
    try
      repeat
        if SR.Attr and faDirectory <> 0 then
          DeleteTree(UserPluginsFolder + '\' + SR.Name);
      until FindNext(SR) <> 0;
    finally
      System.SysUtils.FindClose(SR);
    end;
end;

function TempFolder(const AKind: string): string;
begin
  Result := UserPluginsFolder + '\.' + AKind + '-' +
    TGUID.NewGuid.ToString.Trim(['{', '}']);
end;

// Exchanges the folders, or leaves everything as it was
procedure Exchange(const ANew, AFolder: string);
var
  Old: string;
  HasOld, HasEnvironment: Boolean;
begin
  Old := TempFolder('old');
  HasOld := DirectoryExists(AFolder);
  HasEnvironment := False;
  if HasOld then
    Move(AFolder, Old);
  try
    if HasOld and DirectoryExists(Old + '\' + Environment) then
    begin
      Move(Old + '\' + Environment, ANew + '\' + Environment);
      HasEnvironment := True;
    end;
    Move(ANew, AFolder);
  except
    if HasEnvironment then
      MoveFile(PChar(ANew + '\' + Environment),
        PChar(Old + '\' + Environment));
    if HasOld then
      MoveFile(PChar(Old), PChar(AFolder));
    raise;
  end;
  if HasOld then
    DeleteTree(Old);
end;

// Loading the folder only reads the beginning of the scripts
procedure CheckScripts(APlugin: TPluginFolder; const AFolder: string);
var
  Script: TScriptProgram;
  Filename: string;
begin
  Script := TScriptProgram.Create;
  try
    for Filename in TDirectory.GetFiles(AFolder, '*.ms') do
      try
        try
          LoadScriptFile(Script, Filename);
        except
          // An older version of the plugin can be installed, which does not
          // have all commands. Not always, the script can also use the folder
          on E: EMissingPlugin do
            raise;
          on E: EScriptError do
            LoadScriptFile(Script, Filename, [APlugin]);
        end;
      except
        on E: EMissingPlugin do
          ; // can be installed later
        on E: EScriptError do
          raise EPluginError.Create(ExtractFileName(Filename) + ': ' +
            E.Message);
      end;
  finally
    Script.Free;
  end;
end;

procedure InstallPlugin(const ACatalog: TCatalog; const AEntry: TCatalogEntry;
  const APackage: TBytes; AForce: Boolean);
var
  Installed: TInstalledPlugin;
  Plugin: TPluginFolder;
  Temp, Folder, Target: string;
begin
  CheckPluginName(AEntry.Name);
  Target := UserPluginsFolder + '\' + AEntry.Name;
  if FindInstalledPlugin(AEntry.Name, Installed) then
  begin
    CheckOrigin(Installed);
    Target := Installed.Folder;
    if not AForce then
      CheckUnchanged(Installed.Name, Installed.Folder);
  end;

  if not ForceDirectories(UserPluginsFolder) then
    RaiseLastOSError;
  DeleteOldFolders;
  // the name of the folder is the name of the plugin
  Temp := TempFolder('new');
  Folder := Temp + '\' + AEntry.Name;
  try
    if not ForceDirectories(Folder) then
      RaiseLastOSError;
    try
      Unpack(APackage, Folder);
    except
      on E: Exception do
        raise EPluginError.CreateFmt(stdInstallZip,
          [AEntry.Name, E.Message]);
    end;
    try
      Plugin := LoadPluginFolder(Folder);
      if Plugin.Errors.Count > 0 then
        raise EPluginError.Create(Plugin.Errors.ValueFromIndex[0]);
      CheckScripts(Plugin, Folder);
    except
      on E: Exception do
        raise EPluginError.CreateFmt(stdInstallScript,
          [AEntry.Name, E.Message.Replace(Folder + '\', '')]);
    end;
    WriteRecord(Folder, ACatalog.Address, AEntry);
    Exchange(Folder, Target);
  finally
    DeleteTree(Temp);
  end;
  ReloadInstalledPlugins;
end;

procedure RemovePlugin(const AName: string; AForce: Boolean);
var
  Installed, Plugin: TInstalledPlugin;
  Old: string;
begin
  if not FindInstalledPlugin(AName, Installed) then
    raise EPluginError.CreateFmt(stdInstallUnknown, [AName]);
  // it can be covered by one which became part of Make Studio
  for Plugin in ListInstalledPlugins do
    if SameText(Plugin.Name, AName) and (Plugin.Origin = poCatalog) then
      Installed := Plugin;
  CheckOrigin(Installed);
  if not AForce then
    CheckUnchanged(Installed.Name, Installed.Folder);
  // either everything is removed or nothing
  Old := TempFolder('old');
  Move(Installed.Folder, Old);
  DeleteTree(Old);
  ReloadInstalledPlugins;
end;

end.
