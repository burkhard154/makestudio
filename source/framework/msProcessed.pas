(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

File with the entries which "for each" has already processed (only-new).
One line per event, each a JSON object. Lines are only appended, so a crash
can at most damage the last one. See doc/script-format.md.
-----------------------------------------------------------------------------*)

unit msProcessed;

interface

uses
  System.SysUtils, System.Classes, System.Generics.Collections;

type
  // How an entry is recognized. State: for files size and time, a file with
  // another state is new
  TProcessedKey = record
    Kind: string; // stdkFile, ...
    Name: string;
    State: string;
  end;

  // The file is locked as long as the object exists
  TProcessedFile = class
  private
    FFilename: string;
    FStream: THandleStream;
    FKeys: TDictionary<string, TProcessedKey>;
    procedure Load;
    procedure WriteLine(const AText: string);
    procedure Append(const AKey: TProcessedKey; AIsForgotten: Boolean);
  public
    constructor Create(const AFilename: string);
    destructor Destroy; override;

    function Contains(const AKey: TProcessedKey): Boolean;
    procedure Add(const AKey: TProcessedKey);
    // Forgets all entries which are not in the list. Returns their number
    function KeepOnly(const AKeys: TArray<TProcessedKey>): Integer;
    // State is empty if the file does not exist
    function GetFileKey(const APath: string): TProcessedKey;

    property Filename: string read FFilename;
  end;

const
  stdkFile = 'file';
  stdkFolder = 'folder';
  stdkEntry = 'entry';
  stdkKey = 'key';

// Same entry, the state can differ
function KeyId(const AKey: TProcessedKey): string;
// Seconds since the last change. False: the file does not exist
function GetFileAge(const APath: string; out ASeconds: Double): Boolean;
// Another program has opened the file for writing
function IsBeingWritten(const APath: string): Boolean;

resourcestring
  stdErrProcessedOpen = 'The file "%s" of only-new cannot be opened: %s';
  stdErrProcessedBusy = 'The file "%s" of only-new is in use. The script is ' +
    'probably running a second time';
  stdErrProcessedKind = 'The file "%s" was not written by only-new';
  stdErrProcessedLine = 'The file "%s" of only-new is damaged in line %d';

implementation

uses
  System.JSON, System.DateUtils, Winapi.Windows;

const
  Header = '{"makestudio":"processed entries","format":1}';
  stdcState = 'state';
  stdcTime = 'time';
  stdcForgotten = 'forgotten';

function KeyId(const AKey: TProcessedKey): string;
begin
  Result := AKey.Name;
  if (AKey.Kind = stdkFile) or (AKey.Kind = stdkFolder) then
    Result := AnsiLowerCase(Result);
  Result := AKey.Kind + ':' + Result;
end;

function GetFileData(const APath: string;
  out AData: TWin32FileAttributeData): Boolean;
begin
  Result := GetFileAttributesEx(PChar(APath), GetFileExInfoStandard, @AData);
end;

function TimeToInt(const ATime: TFileTime): Int64;
begin
  Result := Int64(ATime.dwHighDateTime) shl 32 or ATime.dwLowDateTime;
end;

function GetFileAge(const APath: string; out ASeconds: Double): Boolean;
var
  Data: TWin32FileAttributeData;
  Time: TFileTime;
begin
  ASeconds := 0;
  Result := GetFileData(APath, Data);
  if not Result then
    Exit;
  GetSystemTimeAsFileTime(Time);
  ASeconds := (TimeToInt(Time) - TimeToInt(Data.ftLastWriteTime)) / 1E7;
end;

function IsBeingWritten(const APath: string): Boolean;
var
  Handle: THandle;
begin
  // fails if another program can write
  Handle := CreateFile(PChar(APath), GENERIC_READ, FILE_SHARE_READ or
    FILE_SHARE_DELETE, nil, OPEN_EXISTING, FILE_ATTRIBUTE_NORMAL, 0);
  Result := (Handle = INVALID_HANDLE_VALUE) and
    (GetLastError = ERROR_SHARING_VIOLATION);
  if Handle <> INVALID_HANDLE_VALUE then
    CloseHandle(Handle);
end;

{ TProcessedFile }

constructor TProcessedFile.Create(const AFilename: string);
var
  Handle: THandle;
  Error: Cardinal;
begin
  inherited Create;
  FFilename := AFilename;
  FKeys := TDictionary<string, TProcessedKey>.Create;
  // others can read, but not write
  Handle := CreateFile(PChar(AFilename), GENERIC_READ or GENERIC_WRITE,
    FILE_SHARE_READ, nil, OPEN_ALWAYS, FILE_ATTRIBUTE_NORMAL, 0);
  if Handle = INVALID_HANDLE_VALUE then
  begin
    Error := GetLastError;
    if Error = ERROR_SHARING_VIOLATION then
      raise Exception.CreateFmt(stdErrProcessedBusy, [AFilename]);
    raise Exception.CreateFmt(stdErrProcessedOpen,
      [AFilename, SysErrorMessage(Error)]);
  end;
  FStream := THandleStream.Create(Handle);
  Load;
end;

destructor TProcessedFile.Destroy;
begin
  if FStream <> nil then
    CloseHandle(FStream.Handle);
  FStream.Free;
  FKeys.Free;
  inherited;
end;

procedure TProcessedFile.Load;
var
  Bytes: TBytes;
  Text, S: string;
  Lines: TArray<string>;
  I, Size: Integer;
  Json: TJSONValue;
  Key: TProcessedKey;
  Kind: string;
begin
  if FStream.Size = 0 then
  begin
    WriteLine(Header);
    Exit;
  end;
  SetLength(Bytes, FStream.Size);
  FStream.ReadBuffer(Bytes, Length(Bytes));

  // the last line is not complete after a crash
  Size := Length(Bytes);
  while (Size > 0) and (Bytes[Size - 1] <> 10) do
    Dec(Size);
  try
    Text := TEncoding.UTF8.GetString(Bytes, 0, Size);
  except
    on E: EEncodingError do
      raise Exception.CreateFmt(stdErrProcessedKind, [FFilename]);
  end;
  // editors can add a mark at the beginning
  Lines := Text.TrimLeft([#$FEFF]).Replace(#13, '').Split([#10]);
  if (Size = 0) and Header.StartsWith(TEncoding.ANSI.GetString(Bytes)) then
  begin
    FStream.Size := 0;
    WriteLine(Header);
    Exit;
  end;
  if (Length(Lines) = 0) or (Trim(Lines[0]) <> Header) then
    raise Exception.CreateFmt(stdErrProcessedKind, [FFilename]);

  for I := 1 to High(Lines) do
  begin
    if Trim(Lines[I]) = '' then
      Continue;
    Json := TJSONObject.ParseJSONValue(Lines[I]);
    try
      Key.Kind := '';
      if Json is TJSONObject then
        for Kind in TArray<string>.Create(stdkFile, stdkFolder, stdkEntry,
          stdkKey) do
          if Json.TryGetValue<string>(Kind, Key.Name) then
          begin
            Key.Kind := Kind;
            Break;
          end;
      if Key.Kind = '' then
        raise Exception.CreateFmt(stdErrProcessedLine, [FFilename, I + 1]);
      Key.State := '';
      Json.TryGetValue<string>(stdcState, Key.State);
      if Json.TryGetValue<string>(stdcForgotten, S) then
        FKeys.Remove(KeyId(Key))
      else
        FKeys.AddOrSetValue(KeyId(Key), Key);
    finally
      Json.Free;
    end;
  end;

  if Size < Length(Bytes) then
    FStream.Size := Size;
end;

procedure TProcessedFile.WriteLine(const AText: string);
var
  Bytes: TBytes;
begin
  Bytes := TEncoding.UTF8.GetBytes(AText + sLineBreak);
  FStream.Seek(0, soEnd);
  FStream.WriteBuffer(Bytes, Length(Bytes));
  // it must be there after a power failure
  FlushFileBuffers(FStream.Handle);
end;

procedure TProcessedFile.Append(const AKey: TProcessedKey;
  AIsForgotten: Boolean);
var
  Line: TJSONObject;
begin
  Line := TJSONObject.Create;
  try
    Line.AddPair(AKey.Kind, AKey.Name);
    if AIsForgotten then
      Line.AddPair(stdcForgotten, 'yes')
    else if AKey.State <> '' then
      Line.AddPair(stdcState, AKey.State);
    // only for people
    Line.AddPair(stdcTime, DateToISO8601(Now, False));
    WriteLine(Line.ToJSON([TJSONAncestor.TJSONOutputOption.EncodeBelow32]));
  finally
    Line.Free;
  end;
end;

function TProcessedFile.Contains(const AKey: TProcessedKey): Boolean;
var
  Key: TProcessedKey;
begin
  Result := FKeys.TryGetValue(KeyId(AKey), Key) and (Key.State = AKey.State);
end;

procedure TProcessedFile.Add(const AKey: TProcessedKey);
begin
  if Contains(AKey) then
    Exit;
  Append(AKey, False);
  FKeys.AddOrSetValue(KeyId(AKey), AKey);
end;

function TProcessedFile.KeepOnly(const AKeys: TArray<TProcessedKey>): Integer;
var
  Found: TDictionary<string, Boolean>;
  Key: TProcessedKey;
begin
  Result := 0;
  Found := TDictionary<string, Boolean>.Create;
  try
    for Key in AKeys do
      Found.AddOrSetValue(KeyId(Key), True);
    for Key in FKeys.Values.ToArray do
      if not Found.ContainsKey(KeyId(Key)) then
      begin
        Append(Key, True);
        FKeys.Remove(KeyId(Key));
        Inc(Result);
      end;
  finally
    Found.Free;
  end;
end;

function TProcessedFile.GetFileKey(const APath: string): TProcessedKey;
var
  Data: TWin32FileAttributeData;
  Folder: string;
begin
  Result.Kind := stdkFile;
  // the file can be moved together with the folder
  Folder := ExtractFilePath(FFilename);
  Result.Name := APath;
  if AnsiLowerCase(APath).StartsWith(AnsiLowerCase(Folder)) then
    Result.Name := APath.Substring(Length(Folder));
  Result.State := '';
  if GetFileData(APath, Data) then
    Result.State := Format('%d bytes, %d', [Int64(Data.nFileSizeHigh) shl 32
      or Data.nFileSizeLow, TimeToInt(Data.ftLastWriteTime)]);
end;

end.
