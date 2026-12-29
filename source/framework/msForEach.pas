(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Command "for each": repeats the commands up to "end" for every entry of a
variable, of a list, or for every file or folder.
Command "Set list": saves such entries in a variable, one per line.
See doc/script-format.md.
-----------------------------------------------------------------------------*)

unit msForEach;

interface

uses
  System.SysUtils, System.Variants, msErrorHandling, msJson, msProcessed;

const
  // must start with "block." like all commands with begin and end
  IDFOREACHBlock = 'block.foreach';
  IDSETLIST = 'command.setlist';

type
  // the order is used in the files
  TForEachSource = (fsVariable, fsList, fsFiles, fsFolders);

  // Common parameters of both commands
  TEntriesCommand = class(TErrorBlock)
  private
    FVarname: string;
    FSource: TForEachSource;
    FValue: string;
    FSubfolders: Boolean;
    FEntries: TArray<string>;
  protected
    function GetRunEntries: TArray<TJsonItem>;
    function EntriesCaption: string;
    function EditItem: WordBool; override; safecall;
    function Get_ParamValues(const ParamName: WideString): WideString;
      override; safecall;
    procedure Set_ParamValues(const ParamName: WideString;
      const Value: WideString); override; safecall;
    function Get_ParamNames(Index: Integer): WideString; override; safecall;
    function Get_ParamCount: Integer; override; safecall;
  public
    // full path, variables are replaced
    function ResolveRunPath(const APath: string): string;
    property Varname: string read FVarname write FVarname;
    property Source: TForEachSource read FSource write FSource;
    // name of the variable, or path with wildcards
    property Value: string read FValue write FValue;
    property Subfolders: Boolean read FSubfolders write FSubfolders;
    property Entries: TArray<string> read FEntries write FEntries;
  end;

  TForEachBlock = class(TEntriesCommand)
  private
    // The entries are determined once, when the loop begins
    FIsRunning: Boolean;
    FRunEntries: TArray<TJsonItem>;
    FRunIndex: Integer;
    FOnlyNew: string;
    FKey: string;
    FForgetMissing: Boolean;
    FMinAge: Integer;
    FKeepGoing: Boolean;
    // only while the loop is running with OnlyNew
    FProcessed: TProcessedFile;
    FRunKey: TProcessedKey;
    FFailed: TArray<string>; // names and errors
    procedure CheckOptions;
    procedure SkipUnfinished;
    procedure SelectNew;
    function GetKey(const AItem: TJsonItem): TProcessedKey;
    procedure StopLoop;
  protected
    function ExecuteItem: WordBool; override; safecall;
    function Get_Caption: WideString; override; safecall;
    function Notify(const Notification: WideString; Parameter: OleVariant)
      : OleVariant; override; safecall;
    function Get_ParamValues(const ParamName: WideString): WideString;
      override; safecall;
    procedure Set_ParamValues(const ParamName: WideString;
      const Value: WideString); override; safecall;
    function Get_ParamNames(Index: Integer): WideString; override; safecall;
    function Get_ParamCount: Integer; override; safecall;
  public
    constructor CreateBlock(const ACaption: string); override;
    destructor Destroy; override;
    // File with the processed entries. Is empty if OnlyNew is not used
    function GetProcessedFilename: string;
    // An error in the loop. True: the loop continues with the next entry
    function HandleEntryError(const AMessage: string): Boolean;

    property OnlyNew: string read FOnlyNew write FOnlyNew;
    // value of a JSON entry by which it is recognized, else the whole entry
    property Key: string read FKey write FKey;
    property ForgetMissing: Boolean read FForgetMissing write FForgetMissing;
    // seconds
    property MinAge: Integer read FMinAge write FMinAge;
    property KeepGoing: Boolean read FKeepGoing write FKeepGoing;
  end;

  // With the source fsVariable the result is the number of its entries
  TSetListCommand = class(TEntriesCommand)
  private
    FAppend: Boolean;
  protected
    function ExecuteItem: WordBool; override; safecall;
    function Get_Caption: WideString; override; safecall;
    function Get_ParamValues(const ParamName: WideString): WideString;
      override; safecall;
    procedure Set_ParamValues(const ParamName: WideString;
      const Value: WideString); override; safecall;
    function Get_ParamNames(Index: Integer): WideString; override; safecall;
    function Get_ParamCount: Integer; override; safecall;
  public
    constructor CreateBlock(const ACaption: string); override;

    property Append: Boolean read FAppend write FAppend;
  end;

// All lines which are not empty
function SplitEntries(const AText: string): TArray<string>;
// Fixed entries for the dialog, one per line. Entries which would get lost or
// change (empty, spaces at the beginning or end) are written in quotes
function EntriesToText(const AEntries: TArray<string>): string;
function TextToEntries(const AText: string): TArray<string>;
// Full names, sorted. Raises an exception if the folder does not exist
function FindEntries(const AMask: string; AFolders, ASubfolders: Boolean)
  : TArray<string>;

const
  // a keyword of the scripts is not translated
  stdFOREACHCaption = 'for each';

resourcestring
  stdForEachFiles = 'files %s';
  stdForEachFolders = 'folders %s';
  stdForEachSubfolders = ' and subfolders';
  stdForEachEntries = '%d entries';
  stdForEachCount = 'for each %s: %d entries';
  stdForEachValue = '%s = "%s"';
  stdForEachOnlyNew = ' (only new)';
  stdForEachNew = '%d of %d entries are new';
  stdForEachForgotten = '%d entries do not exist any more and are forgotten';
  stdForEachUnfinished = 'Skipped, the file is still being written: %s';
  stdForEachNext = 'Continue with the next entry of "for each %s"';
  stdForEachMore = '... and %d more';
  stdErrForEachFailed = '%d of %d entries failed:';
  stdErrForEachNeedsNew = '"%s" is only possible together with "only-new"';
  stdErrForEachNeedsFiles = '"min-age" is only possible with files';
  stdErrForEachNeedsJson = '"key" is only possible with the entries of a ' +
    'variable';
  stdErrForEachKey = 'The entry has no value "%s": %s';
  stdErrForEachSecret = 'An entry contains a password and cannot be noted by ' +
    '"only-new"';
  stdErrEntriesVariable = 'The variable "%s" does not exist';
  stdErrEntriesFolder = 'The folder "%s" does not exist';
  stdSetListCaption = 'Set list';
  stdSetListTo = 'Set list <%s> = %s';
  stdSetListAppend = 'Add to list <%s>: %s';
  stdSetListCount = 'Set variable <%s> = number of entries in <%s>';
  stdSetListResult = 'Variable "%s": %d entries';

// To compare messages: the number of entries changes with every new file, the
// failed ones do not
function RemoveEntryTotals(const AMessage: string): string;

implementation

uses
  System.Classes, System.StrUtils, System.JSON, System.RegularExpressions,
  System.Generics.Collections, msProgram, msSecrets, msScriptFormat,
  msEditForEach;

const
  stdcSource = 'Source';
  stdcValue = 'Value';
  stdcSubfolders = 'Subfolders';
  stdcEntryCount = 'EntryCount';
  stdcEntry = 'Entry';
  stdcListAppend = 'Append';

  stdcOnlyNew = 'OnlyNew';
  stdcKey = 'Key';
  stdcForgetMissing = 'ForgetMissing';
  stdcMinAge = 'MinAge';
  stdcKeepGoing = 'KeepGoing';
  ForEachParams: array [0 .. 4] of string = (stdcOnlyNew, stdcKey,
    stdcForgetMissing, stdcMinAge, stdcKeepGoing);

  MaxCaption = 60;
  MaxFailed = 10; // in the message

function RemoveEntryTotals(const AMessage: string): string;
var
  Pattern: string;
begin
  Pattern := TRegEx.Escape(stdErrForEachFailed)
    .Replace('%d', '(\d+)', []).Replace('%d', '\d+', []);
  Result := TRegEx.Replace(AMessage, Pattern, '$1 failed:');
end;

function SplitEntries(const AText: string): TArray<string>;
var
  S: string;
begin
  Result := nil;
  for S in AText.Replace(#13, #10).Split([#10]) do
    if Trim(S) <> '' then
      Result := Result + [Trim(S)];
end;

// The entries of a JSON list or of a text with one entry per line
function GetEntries(const AText: string): TArray<TJsonItem>;
var
  S: string;
begin
  if not GetJsonEntries(AText, Result) then
    for S in SplitEntries(AText) do
      Result := Result + [TextToItem(S)];
end;

function EntriesToText(const AEntries: TArray<string>): string;
var
  S: string;
begin
  Result := '';
  for S in AEntries do
    if (S = '') or (S <> Trim(S)) or S.StartsWith('"') then
      Result := Result + '"' + S.Replace('"', '""') + '"' + sLineBreak
    else
      Result := Result + S + sLineBreak;
end;

function TextToEntries(const AText: string): TArray<string>;
var
  I: Integer;
  S: string;
begin
  Result := SplitEntries(AText);
  for I := 0 to High(Result) do
    if (Length(Result[I]) >= 2) and Result[I].StartsWith('"') and
      Result[I].EndsWith('"') then
    begin
      S := Copy(Result[I], 2, Length(Result[I]) - 2);
      // a single quote inside: the line is not written in quotes
      if not S.Replace('""', '').Contains('"') then
        Result[I] := S.Replace('""', '"');
    end;
end;

function CompareNames(List: TStringList; Index1, Index2: Integer): Integer;
begin
  // does not depend on the language of Windows
  Result := CompareText(List[Index1], List[Index2]);
  if Result = 0 then
    Result := CompareStr(List[Index1], List[Index2]);
end;

function FindEntries(const AMask: string; AFolders, ASubfolders: Boolean)
  : TArray<string>;
var
  Found: TStringList;
  Mask, Ext: string;

  // Windows also compares the short names: *.htm finds *.html
  function Fits(const AName: string): Boolean;
  begin
    Result := (Ext = '') or (Ext.IndexOfAny(['*', '?']) >= 0) or
      SameText(ExtractFileExt(AName), Ext);
  end;

  procedure Search(const AFolder: string);
  var
    SR: TSearchRec;
  begin
    if FindFirst(AFolder + Mask, faAnyFile, SR) = 0 then
      try
        repeat
          if (SR.Name <> '.') and (SR.Name <> '..') and
            ((SR.Attr and faDirectory <> 0) = AFolders) and Fits(SR.Name) then
            Found.Add(AFolder + SR.Name);
        until FindNext(SR) <> 0;
      finally
        FindClose(SR);
      end;

    if ASubfolders and (FindFirst(AFolder + '*', faAnyFile, SR) = 0) then
      try
        repeat
          // links could lead to an endless recursion
          if (SR.Name <> '.') and (SR.Name <> '..') and
            (SR.Attr and faDirectory <> 0) and (SR.Attr and faSymLink = 0) then
            Search(AFolder + SR.Name + '\');
        until FindNext(SR) <> 0;
      finally
        FindClose(SR);
      end;
  end;

var
  Folder: string;
begin
  Folder := ExtractFilePath(AMask);
  Mask := ExtractFileName(AMask);
  if Mask = '' then
    Mask := '*';
  Ext := ExtractFileExt(Mask);
  if not DirectoryExists(Folder) then
    raise Exception.CreateFmt(stdErrEntriesFolder, [Folder]);
  Found := TStringList.Create;
  try
    Search(Folder);
    Found.CustomSort(CompareNames);
    Result := Found.ToStringArray;
  finally
    Found.Free;
  end;
end;

procedure LogMessage(const AText: string);
begin
  if Assigned(ProgramAddLog) then
    ProgramAddLog(AText);
end;

{ TEntriesCommand }

function TEntriesCommand.EditItem: WordBool;
begin
  Result := DlgEditEntries(Self);
end;

function TEntriesCommand.GetRunEntries: TArray<TJsonItem>;
var
  Item: TJsonItem;
  S: string;
begin
  Result := nil;
  case FSource of
    fsVariable:
      begin
        if not VarhandlerRef.FindItem(FValue, Item) then
          raise Exception.CreateFmt(stdErrEntriesVariable, [FValue]);
        Result := GetEntries(VarToStr(Item.Value));
      end;
    fsList:
      for S in FEntries do
        Result := Result + [TextToItem(VarhandlerRef.ReplaceVarsInString(S))];
  else
    for S in FindEntries(ResolveRunPath(FValue), FSource = fsFolders,
      FSubfolders) do
      Result := Result + [TextToItem(S)];
  end;
end;

function TEntriesCommand.ResolveRunPath(const APath: string): string;
begin
  Result := VarhandlerRef.ReplaceVarsInString(APath);
  if IsRelativePath(Result) then
    Result := IncludeTrailingPathDelimiter
      (VarToStr(VarhandlerRef.GetVar(stdcActiveScriptDir))) + Result;
  Result := ExpandFileName(Result);
end;

{ TForEachBlock }

constructor TForEachBlock.CreateBlock(const ACaption: string);
begin
  inherited CreateBlock(ACaption);
  Varname := 'ENTRY';
end;

destructor TForEachBlock.Destroy;
begin
  FProcessed.Free;
  inherited;
end;

function TForEachBlock.GetProcessedFilename: string;
begin
  Result := '';
  if FOnlyNew <> '' then
    Result := ResolveRunPath(FOnlyNew);
end;

procedure TForEachBlock.StopLoop;
begin
  FIsRunning := False;
  FRunEntries := nil;
  FFailed := nil;
  FreeAndNil(FProcessed); // other loops can use the file
end;

procedure TForEachBlock.CheckOptions;
begin
  if FOnlyNew = '' then
  begin
    if FKey <> '' then
      raise Exception.CreateFmt(stdErrForEachNeedsNew, ['key']);
    if FForgetMissing then
      raise Exception.CreateFmt(stdErrForEachNeedsNew, ['forget-missing']);
  end;
  if (FKey <> '') and (Source <> fsVariable) then
    raise Exception.Create(stdErrForEachNeedsJson);
  if (FMinAge > 0) and (Source <> fsFiles) then
    raise Exception.Create(stdErrForEachNeedsFiles);
end;

// In the text of JSON some characters of a password are written differently
function JsonContainsSecret(AValue: TJSONValue): Boolean;
var
  Pair: TJSONPair;
  Entry: TJSONValue;
begin
  Result := False;
  if AValue is TJSONObject then
  begin
    for Pair in TJSONObject(AValue) do
      if ContainsSecret(Pair.JsonString.Value) or
        JsonContainsSecret(Pair.JsonValue) then
        Exit(True);
  end
  else if AValue is TJSONArray then
  begin
    for Entry in TJSONArray(AValue) do
      if JsonContainsSecret(Entry) then
        Exit(True);
  end
  else if AValue <> nil then
    Result := ContainsSecret(AValue.Value);
end;

function TextContainsSecret(const AText: string): Boolean;
var
  Json: TJSONValue;
begin
  Result := ContainsSecret(AText);
  if Result then
    Exit;
  Json := ParseJson(AText);
  try
    Result := JsonContainsSecret(Json);
  finally
    Json.Free;
  end;
end;

function TForEachBlock.GetKey(const AItem: TJsonItem): TProcessedKey;
var
  Text: string;
  Json, Value: TJSONValue;
begin
  Text := VarToStr(AItem.Value);
  if Source = fsFiles then
    Result := FProcessed.GetFileKey(Text)
  else
  begin
    Result.Kind := stdkEntry;
    Result.Name := Text;
    Result.State := '';
    if Source = fsFolders then
    begin
      Result := FProcessed.GetFileKey(Text);
      Result.Kind := stdkFolder;
      Result.State := '';
    end
    else if FKey <> '' then
    begin
      Json := ParseJson(Text);
      try
        Value := nil;
        if Json <> nil then
          Value := FindJsonPath(Json, FKey);
        if (Value = nil) or (Value is TJSONNull) then
          raise Exception.CreateFmt(stdErrForEachKey, [FKey, Text]);
        Result.Kind := stdkKey;
        Result.Name := VarToStr(GetJsonItem(Value).Value);
      finally
        Json.Free;
      end;
    end;
  end;
  if TextContainsSecret(Result.Name) then
    raise Exception.Create(stdErrForEachSecret);
end;

// Files which another program has not finished are left for the next run
procedure TForEachBlock.SkipUnfinished;
var
  Item: TJsonItem;
  Entries: TArray<TJsonItem>;
  Age: Double;
begin
  Entries := nil;
  for Item in FRunEntries do
    // the clock of a server can be ahead
    if (FMinAge > 0) and GetFileAge(VarToStr(Item.Value), Age) and
      (Abs(Age) < FMinAge) or (FOnlyNew <> '') and
      IsBeingWritten(VarToStr(Item.Value)) then
      LogMessage(Format(stdForEachUnfinished, [VarToStr(Item.Value)]))
    else
      Entries := Entries + [Item];
  FRunEntries := Entries;
end;

procedure TForEachBlock.SelectNew;
var
  Item: TJsonItem;
  Entries: TArray<TJsonItem>;
  Keys: TArray<TProcessedKey>;
  Found: TDictionary<string, Boolean>;
  I, Count: Integer;
begin
  Entries := nil;
  for Item in FRunEntries do
    // the file itself can be in the same folder
    if (Source <> fsFiles) or
      not SameText(VarToStr(Item.Value), FProcessed.Filename) then
      Entries := Entries + [Item];
  SetLength(Keys, Length(Entries));
  for I := 0 to High(Entries) do
    Keys[I] := GetKey(Entries[I]);
  if FForgetMissing then
  begin
    Count := FProcessed.KeepOnly(Keys);
    if Count > 0 then
      LogMessage(Format(stdForEachForgotten, [Count]));
  end;

  FRunEntries := nil;
  Found := TDictionary<string, Boolean>.Create;
  try
    for I := 0 to High(Entries) do
      // the same entry can be in the list twice
      if not FProcessed.Contains(Keys[I]) and
        Found.TryAdd(KeyId(Keys[I]), True) then
        FRunEntries := FRunEntries + [Entries[I]];
  finally
    Found.Free;
  end;
  Count := Length(Entries);
  I := Length(FRunEntries);
  // files which are not new do not have to be opened
  if Source = fsFiles then
    SkipUnfinished;
  LogMessage(Format(stdForEachNew, [I, Count]));
end;

function TForEachBlock.HandleEntryError(const AMessage: string): Boolean;
begin
  Result := FKeepGoing and FIsRunning and (FRunIndex > 0);
  if not Result then
    Exit;
  FFailed := FFailed + [VarToStr(FRunEntries[FRunIndex - 1].Value) + ': ' +
    AMessage];
  FRunKey.Kind := ''; // stays new
  LogMessage(Format(stdForEachNext, [FVarname]));
end;

// False: no more entries, the program continues behind "end"
function TForEachBlock.ExecuteItem: WordBool;
var
  S: string;
  I, Count: Integer;
begin
  if not FIsRunning then
  begin
    CheckOptions;
    try
      if FOnlyNew <> '' then
        FProcessed := TProcessedFile.Create(GetProcessedFilename);
      FRunEntries := GetRunEntries;
      if FProcessed <> nil then
        SelectNew
      else if Source = fsFiles then
        SkipUnfinished;
    except
      StopLoop;
      raise;
    end;
    FRunIndex := 0;
    FRunKey.Kind := '';
    FFailed := nil;
    FIsRunning := True;
    LogMessage(Format(stdForEachCount, [FVarname, Length(FRunEntries)]));
  end
  else if (FProcessed <> nil) and (FRunKey.Kind <> '') then
    // all commands up to "end" were successful
    FProcessed.Add(FRunKey);
  FRunKey.Kind := '';

  Result := FRunIndex <= High(FRunEntries);
  if Result then
  begin
    VarhandlerRef.SetItem(FVarname, FRunEntries[FRunIndex]);
    LogMessage(Format(stdForEachValue, [FVarname,
      VarToStr(FRunEntries[FRunIndex].Value)]));
    // the state before the commands: a file which is changed meanwhile is new
    if FProcessed <> nil then
      FRunKey := GetKey(FRunEntries[FRunIndex]);
    Inc(FRunIndex);
  end
  else
  begin
    S := '';
    Count := Length(FFailed);
    if Count > 0 then
    begin
      S := Format(stdErrForEachFailed, [Count, Length(FRunEntries)]);
      for I := 0 to Count - 1 do
        if I < MaxFailed then
          S := S + sLineBreak + FFailed[I];
      if Count > MaxFailed then
        S := S + sLineBreak + Format(stdForEachMore, [Count - MaxFailed]);
    end;
    StopLoop;
    if S <> '' then
      raise Exception.Create(S);
  end;
end;

// Is called when the loop is entered from above
function TForEachBlock.Notify(const Notification: WideString;
  Parameter: OleVariant): OleVariant;
begin
  Result := False;
  if SameText(Notification, 'Reset') then
    StopLoop;
end;

function TForEachBlock.Get_Caption: WideString;
begin
  Result := Format('%s %s in %s', [stdFOREACHCaption, FVarname,
    EntriesCaption]);
  if FOnlyNew <> '' then
    Result := Result + stdForEachOnlyNew;
end;

function TForEachBlock.Get_ParamValues(const ParamName: WideString)
  : WideString;
begin
  case IndexText(ParamName, ForEachParams) of
    0:
      Result := FOnlyNew;
    1:
      Result := FKey;
    2:
      Result := IntToStr(Ord(FForgetMissing));
    3:
      Result := IntToStr(FMinAge);
    4:
      Result := IntToStr(Ord(FKeepGoing));
  else
    Result := inherited Get_ParamValues(ParamName);
  end;
end;

procedure TForEachBlock.Set_ParamValues(const ParamName, Value: WideString);
begin
  case IndexText(ParamName, ForEachParams) of
    0:
      FOnlyNew := Value;
    1:
      FKey := Value;
    2:
      FForgetMissing := Value = '1';
    3:
      FMinAge := StrToIntDef(Value, 0);
    4:
      FKeepGoing := Value = '1';
  else
    inherited Set_ParamValues(ParamName, Value);
  end;
end;

function TForEachBlock.Get_ParamNames(Index: Integer): WideString;
begin
  if Index <= High(ForEachParams) then
    Result := ForEachParams[Index]
  else
    Result := inherited Get_ParamNames(Index - Length(ForEachParams));
end;

function TForEachBlock.Get_ParamCount: Integer;
begin
  Result := inherited Get_ParamCount + Length(ForEachParams);
end;

{ TEntriesCommand }

function TEntriesCommand.EntriesCaption: string;
var
  S: string;
begin
  case FSource of
    fsVariable:
      S := FValue;
    fsList:
      begin
        S := string.Join(', ', FEntries);
        if (S = '') or (Length(S) > MaxCaption) then
          S := Format(stdForEachEntries, [Length(FEntries)]);
      end;
  else
    S := Format(IfThen(FSource = fsFiles, stdForEachFiles, stdForEachFolders),
      [FValue]);
    if FSubfolders then
      S := S + stdForEachSubfolders;
  end;
  Result := S;
end;

function TEntriesCommand.Get_ParamValues(const ParamName: WideString): WideString;
var
  I: Integer;
begin
  Result := '';
  if SameText(ParamName, stdcVarname) then
    Result := FVarname
  else if SameText(ParamName, stdcSource) then
    Result := IntToStr(Ord(FSource))
  else if SameText(ParamName, stdcValue) then
    Result := FValue
  else if SameText(ParamName, stdcSubfolders) then
    Result := IntToStr(Ord(FSubfolders))
  else if SameText(ParamName, stdcEntryCount) then
    Result := IntToStr(Length(FEntries))
  else if StartsText(stdcEntry, ParamName) and
    TryStrToInt(Copy(ParamName, Length(stdcEntry) + 1), I) and (I >= 1) and
    (I <= Length(FEntries)) then
    Result := FEntries[I - 1];
end;

procedure TEntriesCommand.Set_ParamValues(const ParamName, Value: WideString);
var
  I: Integer;
begin
  if SameText(ParamName, stdcVarname) then
    FVarname := Value
  else if SameText(ParamName, stdcSource) then
  begin
    I := StrToIntDef(Value, 0);
    if (I >= 0) and (I <= Ord(High(TForEachSource))) then
      FSource := TForEachSource(I);
  end
  else if SameText(ParamName, stdcValue) then
    FValue := Value
  else if SameText(ParamName, stdcSubfolders) then
    FSubfolders := Value = '1'
  else if SameText(ParamName, stdcEntryCount) then
  begin
    I := StrToIntDef(Value, 0);
    if I >= 0 then
      SetLength(FEntries, I);
  end
  else if StartsText(stdcEntry, ParamName) and
    TryStrToInt(Copy(ParamName, Length(stdcEntry) + 1), I) and (I >= 1) and
    (I <= Length(FEntries)) then
    FEntries[I - 1] := Value;
end;

function TEntriesCommand.Get_ParamNames(Index: Integer): WideString;
begin
  case Index of
    0:
      Result := stdcVarname;
    1:
      Result := stdcSource;
    2:
      Result := stdcValue;
    3:
      Result := stdcSubfolders;
    4:
      Result := stdcEntryCount;
  else
    Result := stdcEntry + IntToStr(Index - 4);
  end;
end;

function TEntriesCommand.Get_ParamCount: Integer;
begin
  Result := 5 + Length(FEntries);
end;

{ TSetListCommand }

constructor TSetListCommand.CreateBlock(const ACaption: string);
begin
  inherited CreateBlock(ACaption);
  Varname := 'LIST';
  Source := fsList;
end;

function TSetListCommand.ExecuteItem: WordBool;
var
  Entries: TArray<TJsonItem>;
  Entry, Part: TJsonItem;
  List: TArray<string>;
begin
  Entries := GetRunEntries;
  if Source = fsVariable then
  begin
    VarhandlerRef.SetVarEx(Varname, Length(Entries));
    LogMessage(Format(stdForEachValue, [Varname, IntToStr(Length(Entries))]));
  end
  else
  begin
    List := nil;
    if FAppend and VarhandlerRef.VarExists(Varname) then
      Entries := [VarhandlerRef.GetItem(Varname)] + Entries;
    // an entry can contain the name of another list
    for Entry in Entries do
      for Part in GetEntries(VarToStr(Entry.Value)) do
        List := List + SplitEntries(VarToStr(Part.Value));
    VarhandlerRef.SetVarEx(Varname, string.Join(sLineBreak, List));
    LogMessage(Format(stdSetListResult, [Varname, Length(List)]));
  end;
  Result := True;
end;

function TSetListCommand.Get_Caption: WideString;
begin
  if Source = fsVariable then
    Result := Format(stdSetListCount, [Varname, Value])
  else
    Result := Format(IfThen(FAppend, stdSetListAppend, stdSetListTo),
      [Varname, EntriesCaption]);
end;

function TSetListCommand.Get_ParamValues(const ParamName: WideString)
  : WideString;
begin
  if SameText(ParamName, stdcListAppend) then
    Result := IntToStr(Ord(FAppend))
  else
    Result := inherited Get_ParamValues(ParamName);
end;

procedure TSetListCommand.Set_ParamValues(const ParamName, Value: WideString);
begin
  if SameText(ParamName, stdcListAppend) then
    FAppend := Value = '1'
  else
    inherited Set_ParamValues(ParamName, Value);
end;

function TSetListCommand.Get_ParamNames(Index: Integer): WideString;
begin
  if Index = 0 then
    Result := stdcListAppend
  else
    Result := inherited Get_ParamNames(Index - 1);
end;

function TSetListCommand.Get_ParamCount: Integer;
begin
  Result := inherited Get_ParamCount + 1;
end;

end.
