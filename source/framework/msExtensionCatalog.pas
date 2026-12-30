(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Catalog of extensions without a DLL: a JSON file on a web server or in a folder,
with the version and the checksum of every package. See doc/extensions.md.

Everything here can also be used in a thread, except SetCatalogAddress.
-----------------------------------------------------------------------------*)

unit msExtensionCatalog;

interface

uses
  System.SysUtils;

type
  ECatalogError = class(Exception);

  TCatalogEntry = record
    Name: string;
    Version: string;
    Description: string;
    Author: string;
    License: string;
    Needs: string; // other programs, for example Python
    Homepage: string; // empty or https
    Commands: TArray<string>;
    // In the language of the user. English if there is no translation
    LocalDescription: string;
    Languages: TArray<string>; // without English
    Package: string; // file, relative to the catalog
    Sha256: string;
    function Matches(const AText: string): Boolean;
  end;

  TCatalog = record
    Address: string;
    Location: string; // where it was found, the server can forward
    Entries: TArray<TCatalogEntry>;
    function Find(const AName: string; out AEntry: TCatalogEntry): Boolean;
  end;

const
  DefaultCatalogAddress = 'https://raw.githubusercontent.com/burkhard154/' +
    'makestudio-plugins/main/catalog.json';
  // has priority over the setting of the user
  CatalogVariable = 'MAKESTUDIO_CATALOG';

function GetCatalogAddress: string;
// Address of a file, or a folder with catalog.json. Empty = default
procedure SetCatalogAddress(const AAddress: string);

function LoadCatalog(const AAddress: string): TCatalog;
// Raises an exception if the checksum is wrong
function LoadPackage(const ACatalog: TCatalog; const AEntry: TCatalogEntry)
  : TBytes;

// Up to four numbers, for example 1.10.2
function IsVersion(const AText: string): Boolean;
function CompareVersions(const A, B: string): Integer;
function HashOf(const AData: TBytes): string;

implementation

uses
  System.Classes, System.StrUtils, System.Math, System.JSON, System.Hash,
  System.IOUtils, System.Net.HttpClient, System.Net.URLClient, Registry,
  Windows, msUtils, msLanguage, msExtensions, msExtensionLanguage;

resourcestring
  stdCatalogRead = 'The catalog "%s" cannot be read: %s';
  stdCatalogNewer = 'It needs a newer version of Make Studio';
  stdCatalogFormat = 'It is not a catalog of extensions';
  stdCatalogEntry = 'The entry "%s" is incorrect (%s)';
  stdCatalogTwice = 'The extension "%s" is in it twice';
  stdCatalogAddress = 'The address "%s" is not possible. It must begin with ' +
    'https:// or be a file or folder';
  stdPackageLoad = 'The package of the extension "%s" cannot be loaded: %s';
  stdPackageHash = 'The checksum is wrong. The file is damaged or was changed';
  stdDownloadStatus = 'The server answers %d %s';
  stdDownloadSize = 'The file is larger than %d MB';
  stdDownloadRedirects = 'The server forwards too often';

const
  CatalogFormat = 1;
  CatalogFile = 'catalog.json';
  CatalogValue = 'ExtensionCatalog';
  MaxCatalogSize = 10 * 1024 * 1024;
  MaxPackageSize = 200 * 1024 * 1024;

type
  // The size has to be checked while the file is loaded
  TDownload = class
  private
    FMaxSize: Int64;
    FIsTooBig: Boolean;
    procedure ReceiveData(const Sender: TObject; AContentLength,
      AReadCount: Int64; var AAbort: Boolean);
  public
    // AAddress: the last one if the server forwards
    function Load(var AAddress: string; AMaxSize: Int64): TBytes;
  end;

{ Version }

function IsVersion(const AText: string): Boolean;
var
  Part: string;
  C: Char;
begin
  Result := Length(AText.Split(['.'])) in [1 .. 4];
  for Part in AText.Split(['.']) do
  begin
    Result := Result and (Length(Part) in [1 .. 6]);
    for C in Part do
      Result := Result and CharInSet(C, ['0' .. '9']);
  end;
end;

function CompareVersions(const A, B: string): Integer;
var
  PartsA, PartsB: TArray<string>;
  I: Integer;

  function Number(const AParts: TArray<string>): Integer;
  begin
    if I < Length(AParts) then
      Result := StrToIntDef(AParts[I], 0)
    else
      Result := 0;
  end;

begin
  PartsA := A.Split(['.']);
  PartsB := B.Split(['.']);
  for I := 0 to 3 do
  begin
    Result := CompareValue(Number(PartsA), Number(PartsB));
    if Result <> 0 then
      Exit;
  end;
  Result := 0;
end;

function HashOf(const AData: TBytes): string;
var
  Stream: TBytesStream;
begin
  Stream := TBytesStream.Create(AData);
  try
    Result := THashSHA2.GetHashString(Stream);
  finally
    Stream.Free;
  end;
end;

{ Address }

function IsWebAddress(const AAddress: string): Boolean;
begin
  Result := StartsText('https://', AAddress) or
    StartsText('http://', AAddress);
end;

procedure CheckAddress(const AAddress: string);
var
  Host: string;
begin
  if StartsText('https://', AAddress) then
    Exit;
  if StartsText('http://', AAddress) then
  begin
    // only for tests, otherwise the catalog could be changed on its way
    Host := TURI.Create(AAddress).Host;
    if SameText(Host, 'localhost') or (Host = '127.0.0.1') then
      Exit;
    raise ECatalogError.CreateFmt(stdCatalogAddress, [AAddress]);
  end;
  if AAddress.Contains('://') then
    raise ECatalogError.CreateFmt(stdCatalogAddress, [AAddress]);
end;

function GetCatalogAddress: string;
var
  Reg: TRegistry;
begin
  Result := Trim(GetEnvironmentVariable(CatalogVariable));
  if Result <> '' then
    Exit;
  Reg := TRegistry.Create(KEY_READ);
  try
    if Reg.OpenKeyReadOnly(GetMakeStudioBaseRegistryKey) and
      Reg.ValueExists(CatalogValue) then
      Result := Trim(Reg.ReadString(CatalogValue));
  finally
    Reg.Free;
  end;
  if Result = '' then
    Result := DefaultCatalogAddress;
end;

procedure SetCatalogAddress(const AAddress: string);
var
  Reg: TRegistry;
  Address: string;
begin
  Address := Trim(AAddress);
  if Address <> '' then
  begin
    CheckAddress(Address);
    if not IsWebAddress(Address) then
      Address := ExpandFileName(Address);
  end;
  Reg := TRegistry.Create;
  try
    if not Reg.OpenKey(GetMakeStudioBaseRegistryKey, True) then
      RaiseLastOSError;
    if (Address = '') or SameText(Address, DefaultCatalogAddress) then
      Reg.DeleteValue(CatalogValue)
    else
      Reg.WriteString(CatalogValue, Address);
  finally
    Reg.Free;
  end;
end;

{ Download }

procedure TDownload.ReceiveData(const Sender: TObject; AContentLength,
  AReadCount: Int64; var AAbort: Boolean);
begin
  if (AReadCount > FMaxSize) or (AContentLength > FMaxSize) then
  begin
    FIsTooBig := True;
    AAbort := True;
  end;
end;

function TDownload.Load(var AAddress: string; AMaxSize: Int64): TBytes;
var
  Client: THTTPClient;
  Response: IHTTPResponse;
  Stream: TMemoryStream;
  I: Integer;
begin
  FMaxSize := AMaxSize;
  FIsTooBig := False;
  Client := THTTPClient.Create;
  Stream := TMemoryStream.Create;
  try
    Client.UserAgent := 'MakeStudio';
    Client.ConnectionTimeout := 15000;
    Client.ResponseTimeout := 30000;
    // every new address has to be checked
    Client.HandleRedirects := False;
    Client.OnReceiveData := ReceiveData;
    for I := 1 to 6 do
    begin
      CheckAddress(AAddress);
      Stream.Clear;
      try
        Response := Client.Get(AAddress, Stream);
      except
        if not FIsTooBig then
          raise;
      end;
      if FIsTooBig or (Stream.Size > AMaxSize) then
        raise ECatalogError.CreateFmt(stdDownloadSize,
          [AMaxSize div (1024 * 1024)]);
      case Response.StatusCode of
        200:
          begin
            SetLength(Result, Stream.Size);
            if Stream.Size > 0 then
              Move(Stream.Memory^, Result[0], Stream.Size);
            Exit;
          end;
        301, 302, 303, 307, 308:
          AAddress := TURI.PathRelativeToAbs(Response.HeaderValue['Location'],
            TURI.Create(AAddress));
      else
        raise ECatalogError.CreateFmt(stdDownloadStatus,
          [Response.StatusCode, Response.StatusText]);
      end;
    end;
    raise ECatalogError.Create(stdDownloadRedirects);
  finally
    Stream.Free;
    Client.Free;
  end;
end;

function LoadFile(var AAddress: string; AMaxSize: Int64): TBytes;
var
  Download: TDownload;
begin
  if IsWebAddress(AAddress) then
  begin
    Download := TDownload.Create;
    try
      Result := Download.Load(AAddress, AMaxSize);
    finally
      Download.Free;
    end;
  end
  else
  begin
    CheckAddress(AAddress);
    Result := TFile.ReadAllBytes(AAddress);
  end;
end;

{ Catalog }

// Texts of others are shown in one line, without control characters
function CleanText(const AText: string): string;
var
  I: Integer;
begin
  Result := AText;
  for I := 1 to Length(Result) do
    if (Result[I] < ' ') or (Result[I] = #127) or
      ((Result[I] >= #$80) and (Result[I] < #$A0)) then
      Result[I] := ' ';
  Result := Trim(Result);
end;

function GetText(AObject: TJSONObject; const AName: string): string;
begin
  Result := '';
  if AObject.Values[AName] is TJSONString then
    Result := CleanText(TJSONString(AObject.Values[AName]).Value);
end;

// Only a file below the catalog
function IsPackageName(const AText: string): Boolean;
var
  C: Char;
begin
  Result := EndsText('.zip', AText) and not AText.Contains('..') and
    not StartsStr('/', AText);
  for C in AText do
    Result := Result and CharInSet(C, ['a' .. 'z', 'A' .. 'Z', '0' .. '9',
      '.', '-', '_', '/']);
end;

function IsHash(const AText: string): Boolean;
var
  C: Char;
begin
  Result := Length(AText) = 64;
  for C in AText do
    Result := Result and CharInSet(C, ['0' .. '9', 'a' .. 'f', 'A' .. 'F']);
end;

// "descriptions": {"de": "..."}
procedure ReadLanguages(AItem: TJSONObject; var AEntry: TCatalogEntry);
var
  P: TJSONPair;
  Language: string;
begin
  AEntry.LocalDescription := AEntry.Description;
  if AItem.Values['languages'] is TJSONArray then
    for var Value in TJSONArray(AItem.Values['languages']) do
      if (Value is TJSONString) and IsLanguageCode(Value.Value) then
        AEntry.Languages := AEntry.Languages + [Value.Value];
  if not(AItem.Values['descriptions'] is TJSONObject) then
    Exit;
  // "de-CH" uses the text for "de" if there is none of its own
  Language := GetProgramLanguage;
  while Language <> '' do
  begin
    for P in TJSONObject(AItem.Values['descriptions']) do
      if SameText(P.JsonString.Value, Language) and
        (CleanText(P.JsonValue.Value) <> '') then
      begin
        AEntry.LocalDescription := CleanText(P.JsonValue.Value);
        Exit;
      end;
    Language := Copy(Language, 1, Language.LastIndexOf('-'));
  end;
end;

function ReadEntry(AValue: TJSONValue): TCatalogEntry;

  procedure Check(AIsCorrect: Boolean; const AField: string);
  begin
    if not AIsCorrect then
      raise ECatalogError.CreateFmt(stdCatalogEntry, [Result.Name, AField]);
  end;

var
  Item: TJSONObject;
  Command: TJSONValue;
begin
  Result := Default (TCatalogEntry);
  if not(AValue is TJSONObject) then
    raise ECatalogError.Create(stdCatalogFormat);
  Item := TJSONObject(AValue);
  Result.Name := GetText(Item, 'name');
  Check(IsExtensionName(Result.Name), 'name');
  Result.Version := GetText(Item, 'version');
  Check(IsVersion(Result.Version), 'version');
  Result.Package := GetText(Item, 'package');
  Check(IsPackageName(Result.Package), 'package');
  Result.Sha256 := GetText(Item, 'sha256');
  Check(IsHash(Result.Sha256), 'sha256');
  Result.Description := GetText(Item, 'description');
  ReadLanguages(Item, Result);
  Result.Author := GetText(Item, 'author');
  Result.License := GetText(Item, 'license');
  Result.Needs := GetText(Item, 'needs');
  // it is opened by Windows, so it must not be a program
  Result.Homepage := GetText(Item, 'homepage');
  if not StartsText('https://', Result.Homepage) then
    Result.Homepage := '';
  if Item.Values['commands'] is TJSONArray then
    for Command in TJSONArray(Item.Values['commands']) do
      if Command is TJSONString then
        Result.Commands := Result.Commands +
          [CleanText(TJSONString(Command).Value)];
end;

function ReadCatalog(const AData: TBytes): TArray<TCatalogEntry>;
var
  Root: TJSONValue;
  Value: TJSONValue;
  Entry, Other: TCatalogEntry;
begin
  Result := nil;
  Root := nil;
  try
    try
      Root := TJSONObject.ParseJSONValue(TEncoding.UTF8.GetString(AData)
        .TrimLeft([#$FEFF]));
    except
      on EEncodingError do
        ; // the same message
    end;
    if not(Root is TJSONObject) or
      not(TJSONObject(Root).Values['format'] is TJSONNumber) then
      raise ECatalogError.Create(stdCatalogFormat);
    if TJSONNumber(TJSONObject(Root).Values['format']).AsDouble > CatalogFormat
    then
      raise ECatalogError.Create(stdCatalogNewer);
    if not(TJSONObject(Root).Values['extensions'] is TJSONArray) then
      raise ECatalogError.Create(stdCatalogFormat);
    for Value in TJSONArray(TJSONObject(Root).Values['extensions']) do
    begin
      Entry := ReadEntry(Value);
      for Other in Result do
        if SameText(Other.Name, Entry.Name) then
          raise ECatalogError.CreateFmt(stdCatalogTwice, [Entry.Name]);
      Result := Result + [Entry];
    end;
  finally
    Root.Free;
  end;
end;

function LoadCatalog(const AAddress: string): TCatalog;
begin
  Result.Address := AAddress;
  if not IsWebAddress(AAddress) and DirectoryExists(AAddress) then
    Result.Address := IncludeTrailingPathDelimiter(AAddress) + CatalogFile;
  Result.Location := Result.Address;
  try
    Result.Entries := ReadCatalog(LoadFile(Result.Location, MaxCatalogSize));
  except
    on E: Exception do
      raise ECatalogError.CreateFmt(stdCatalogRead,
        [Result.Address, Trim(E.Message)]);
  end;
end;

function LoadPackage(const ACatalog: TCatalog; const AEntry: TCatalogEntry)
  : TBytes;
var
  Base: string;
begin
  try
    if IsWebAddress(ACatalog.Location) then
    begin
      Base := ACatalog.Location.Split(['?', '#'])[0];
      Base := Copy(Base, 1, Base.LastIndexOf('/') + 1) + AEntry.Package;
    end
    else
      Base := ExtractFilePath(ACatalog.Location) +
        AEntry.Package.Replace('/', '\');
    Result := LoadFile(Base, MaxPackageSize);
    if not SameText(HashOf(Result), AEntry.Sha256) then
      raise ECatalogError.Create(stdPackageHash);
  except
    on E: Exception do
      raise ECatalogError.CreateFmt(stdPackageLoad,
        [AEntry.Name, Trim(E.Message)]);
  end;
end;

{ TCatalog }

function TCatalog.Find(const AName: string; out AEntry: TCatalogEntry)
  : Boolean;
var
  Entry: TCatalogEntry;
begin
  for Entry in Entries do
    if SameText(Entry.Name, AName) then
    begin
      AEntry := Entry;
      Exit(True);
    end;
  Result := False;
end;

{ TCatalogEntry }

function TCatalogEntry.Matches(const AText: string): Boolean;
var
  Part: string;
begin
  Result := True;
  for Part in AText.Split([' '], TStringSplitOptions.ExcludeEmpty) do
    Result := Result and ContainsText(Name + ' ' + Description + ' ' +
      LocalDescription + ' ' +
      string.Join(' ', Commands), Part);
end;

end.
