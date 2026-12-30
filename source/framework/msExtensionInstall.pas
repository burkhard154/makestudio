(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Installs, updates and removes extensions without a DLL in the folder of the user.
Only folders with the file installed.json are changed, they come from a
catalog. It contains the checksums of the files, to notice own changes.
-----------------------------------------------------------------------------*)

unit msExtensionInstall;

interface

uses
  System.SysUtils, msExtensionCatalog;

type
  EExtensionError = class(Exception);
  // Own changes would be lost, possible with AForce
  EExtensionChanged = class(EExtensionError);

  TExtensionOrigin = (poIncluded, poCopied, poCatalog);

  TInstalledExtension = record
    Name: string;
    Folder: string;
    Origin: TExtensionOrigin;
    Version: string; // only poCatalog
  end;

// All folders, also incorrect ones, sorted by name
function ListInstalledExtensions: TArray<TInstalledExtension>;
function FindInstalledExtension(const AName: string;
  out AExtension: TInstalledExtension): Boolean;
function IsUpdate(const AExtension: TInstalledExtension;
  const AEntry: TCatalogEntry): Boolean;

// Raises an exception if it is not from a catalog
procedure CheckOrigin(const AExtension: TInstalledExtension);

// Also replaces an older version. APackage is the result of LoadPackage
procedure InstallExtension(const ACatalog: TCatalog; const AEntry: TCatalogEntry;
  const APackage: TBytes; AForce: Boolean);
procedure RemoveExtension(const AName: string; AForce: Boolean);

resourcestring
  stdInstallUnknown = 'The extension "%s" is not installed';

implementation

uses
  System.Classes, System.StrUtils, System.JSON, System.Zip, System.IOUtils,
  System.Generics.Collections, System.Generics.Defaults, Windows,
  msScriptFormat, msExtensions;

resourcestring
  stdInstallIncluded = 'The extension "%s" is part of Make Studio';
  stdInstallCopied = 'The folder %s was not installed from a catalog. ' +
    'Delete it yourself if you do not need it any more';
  stdInstallChanged = 'Files of the extension "%s" were changed or added in %s:';
  stdInstallMore = '... and %d more';
  stdInstallZip = 'The package of the extension "%s" is incorrect: %s';
  stdInstallZipName = 'The file name "%s" is not possible';
  stdInstallZipSize = 'It is too large';
  stdInstallScript = 'The extension "%s" does not work with this version of ' +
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
    raise EExtensionError.CreateFmt(stdInstallMove,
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

// Raises EExtensionChanged with the names of the files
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
    raise EExtensionChanged.Create(Text);
  finally
    Changed.Free;
    Files.Free;
    Hashes.Free;
    Root.Free;
  end;
end;

{ List }

procedure ReadFolder(const AFolder: string; AIsIncluded: Boolean;
  var AResult: TArray<TInstalledExtension>);
var
  SR: TSearchRec;
  Extension: TInstalledExtension;
  Root: TJSONObject;
begin
  if FindFirst(AFolder + '\*', faDirectory, SR) <> 0 then
    Exit;
  try
    repeat
      if (SR.Attr and faDirectory = 0) or StartsStr('.', SR.Name) then
        Continue;
      Extension := Default (TInstalledExtension);
      Extension.Name := SR.Name;
      Extension.Folder := AFolder + '\' + SR.Name;
      Extension.Origin := poIncluded;
      if not AIsIncluded then
      begin
        Extension.Origin := poCopied;
        Root := ReadRecord(Extension.Folder);
        if Root <> nil then
          try
            Extension.Origin := poCatalog;
            Extension.Version := Root.Values['version'].Value;
          finally
            Root.Free;
          end;
      end;
      AResult := AResult + [Extension];
    until FindNext(SR) <> 0;
  finally
    System.SysUtils.FindClose(SR);
  end;
end;

function ListInstalledExtensions: TArray<TInstalledExtension>;
begin
  Result := nil;
  ReadFolder(ProgramExtensionsFolder, True, Result);
  ReadFolder(UserExtensionsFolder, False, Result);
  TArray.Sort<TInstalledExtension>(Result,
    TComparer<TInstalledExtension>.Construct(
    function(const A, B: TInstalledExtension): Integer
    begin
      Result := CompareText(A.Name, B.Name);
      if Result = 0 then
        Result := Ord(A.Origin) - Ord(B.Origin);
    end));
end;

function FindInstalledExtension(const AName: string;
  out AExtension: TInstalledExtension): Boolean;
var
  Extension: TInstalledExtension;
begin
  for Extension in ListInstalledExtensions do
    if SameText(Extension.Name, AName) then
    begin
      AExtension := Extension;
      Exit(True);
    end;
  Result := False;
end;

function IsUpdate(const AExtension: TInstalledExtension;
  const AEntry: TCatalogEntry): Boolean;
begin
  Result := (AExtension.Origin = poCatalog) and
    SameText(AExtension.Name, AEntry.Name) and
    (CompareVersions(AEntry.Version, AExtension.Version) > 0);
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
    raise EExtensionError.CreateFmt(stdInstallZipName, [AName]);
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
      raise EExtensionError.Create(stdInstallZipSize);
    Size := 0;
    for I := 0 to Zip.FileCount - 1 do
    begin
      Name := Zip.FileName[I];
      CheckZipName(Name.TrimRight(['/']));
      Inc(Size, Zip.FileInfo[I].UncompressedSize);
      if Size > MaxUnpackedSize then
        raise EExtensionError.Create(stdInstallZipSize);
      if EndsStr('/', Name) then
        Continue;
      Name := AFolder + '\' + Name.Replace('/', '\');
      if FileExists(Name) then
        raise EExtensionError.CreateFmt(stdInstallZipName, [Zip.FileName[I]]);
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

procedure CheckOrigin(const AExtension: TInstalledExtension);
begin
  case AExtension.Origin of
    poIncluded:
      raise EExtensionError.CreateFmt(stdInstallIncluded, [AExtension.Name]);
    poCopied:
      raise EExtensionError.CreateFmt(stdInstallCopied, [AExtension.Folder]);
  end;
end;

// Left if a file was in use
procedure DeleteOldFolders;
var
  SR: TSearchRec;
begin
  if FindFirst(UserExtensionsFolder + '\.old-*', faDirectory, SR) = 0 then
    try
      repeat
        if SR.Attr and faDirectory <> 0 then
          DeleteTree(UserExtensionsFolder + '\' + SR.Name);
      until FindNext(SR) <> 0;
    finally
      System.SysUtils.FindClose(SR);
    end;
end;

function TempFolder(const AKind: string): string;
begin
  Result := UserExtensionsFolder + '\.' + AKind + '-' +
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
procedure CheckScripts(AExtension: TExtensionFolder; const AFolder: string);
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
          // An older version of the extension can be installed, which does not
          // have all commands. Not always, the script can also use the folder
          on E: EMissingExtension do
            raise;
          on E: EScriptError do
            LoadScriptFile(Script, Filename, [AExtension]);
        end;
      except
        on E: EMissingExtension do
          ; // can be installed later
        on E: EScriptError do
          raise EExtensionError.Create(ExtractFileName(Filename) + ': ' +
            E.Message);
      end;
  finally
    Script.Free;
  end;
end;

procedure InstallExtension(const ACatalog: TCatalog; const AEntry: TCatalogEntry;
  const APackage: TBytes; AForce: Boolean);
var
  Installed: TInstalledExtension;
  Extension: TExtensionFolder;
  Temp, Folder, Target: string;
begin
  CheckExtensionName(AEntry.Name);
  Target := UserExtensionsFolder + '\' + AEntry.Name;
  if FindInstalledExtension(AEntry.Name, Installed) then
  begin
    CheckOrigin(Installed);
    Target := Installed.Folder;
    if not AForce then
      CheckUnchanged(Installed.Name, Installed.Folder);
  end;

  if not ForceDirectories(UserExtensionsFolder) then
    RaiseLastOSError;
  DeleteOldFolders;
  // the name of the folder is the name of the extension
  Temp := TempFolder('new');
  Folder := Temp + '\' + AEntry.Name;
  try
    if not ForceDirectories(Folder) then
      RaiseLastOSError;
    try
      Unpack(APackage, Folder);
    except
      on E: Exception do
        raise EExtensionError.CreateFmt(stdInstallZip,
          [AEntry.Name, E.Message]);
    end;
    try
      Extension := LoadExtensionFolder(Folder);
      if Extension.Errors.Count > 0 then
        raise EExtensionError.Create(Extension.Errors.ValueFromIndex[0]);
      CheckScripts(Extension, Folder);
    except
      on E: Exception do
        raise EExtensionError.CreateFmt(stdInstallScript,
          [AEntry.Name, E.Message.Replace(Folder + '\', '')]);
    end;
    WriteRecord(Folder, ACatalog.Address, AEntry);
    Exchange(Folder, Target);
  finally
    DeleteTree(Temp);
  end;
  ReloadInstalledExtensions;
end;

procedure RemoveExtension(const AName: string; AForce: Boolean);
var
  Installed, Extension: TInstalledExtension;
  Old: string;
begin
  if not FindInstalledExtension(AName, Installed) then
    raise EExtensionError.CreateFmt(stdInstallUnknown, [AName]);
  // it can be covered by one which became part of Make Studio
  for Extension in ListInstalledExtensions do
    if SameText(Extension.Name, AName) and (Extension.Origin = poCatalog) then
      Installed := Extension;
  CheckOrigin(Installed);
  if not AForce then
    CheckUnchanged(Installed.Name, Installed.Folder);
  // either everything is removed or nothing
  Old := TempFolder('old');
  Move(Installed.Folder, Old);
  DeleteTree(Old);
  ReloadInstalledExtensions;
end;

end.
