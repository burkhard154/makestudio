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
  System.SysUtils, System.Variants, msErrorHandling, msJson;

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
  protected
    function ExecuteItem: WordBool; override; safecall;
    function Get_Caption: WideString; override; safecall;
    function Notify(const Notification: WideString; Parameter: OleVariant)
      : OleVariant; override; safecall;
  public
    constructor CreateBlock(const ACaption: string); override;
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

resourcestring
  stdFOREACHCaption = 'for each';
  stdForEachFiles = 'files %s';
  stdForEachFolders = 'folders %s';
  stdForEachSubfolders = ' and subfolders';
  stdForEachEntries = '%d entries';
  stdForEachCount = 'for each %s: %d entries';
  stdForEachValue = '%s = "%s"';
  stdErrEntriesVariable = 'The variable "%s" does not exist';
  stdErrEntriesFolder = 'The folder "%s" does not exist';
  stdSetListCaption = 'Set list';
  stdSetListTo = 'Set list <%s> = %s';
  stdSetListAppend = 'Add to list <%s>: %s';
  stdSetListCount = 'Set variable <%s> = number of entries in <%s>';
  stdSetListResult = 'Variable "%s": %d entries';

implementation

uses
  System.Classes, System.StrUtils, msProgram, msScriptFormat,
  msEditForEach;

const
  stdcSource = 'Source';
  stdcValue = 'Value';
  stdcSubfolders = 'Subfolders';
  stdcEntryCount = 'EntryCount';
  stdcEntry = 'Entry';
  stdcListAppend = 'Append';

  MaxCaption = 60;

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
  Path, S: string;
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
    Path := VarhandlerRef.ReplaceVarsInString(FValue);
    if IsRelativePath(Path) then
      Path := IncludeTrailingPathDelimiter
        (VarToStr(VarhandlerRef.GetVar(stdcActiveScriptDir))) + Path;
    for S in FindEntries(ExpandFileName(Path), FSource = fsFolders,
      FSubfolders) do
      Result := Result + [TextToItem(S)];
  end;
end;

{ TForEachBlock }

constructor TForEachBlock.CreateBlock(const ACaption: string);
begin
  inherited CreateBlock(ACaption);
  Varname := 'ENTRY';
end;

// False: no more entries, the program continues behind "end"
function TForEachBlock.ExecuteItem: WordBool;
begin
  if not FIsRunning then
  begin
    FRunEntries := GetRunEntries;
    FRunIndex := 0;
    FIsRunning := True;
    LogMessage(Format(stdForEachCount, [FVarname, Length(FRunEntries)]));
  end;

  Result := FRunIndex <= High(FRunEntries);
  if Result then
  begin
    VarhandlerRef.SetItem(FVarname, FRunEntries[FRunIndex]);
    LogMessage(Format(stdForEachValue, [FVarname,
      VarToStr(FRunEntries[FRunIndex].Value)]));
    Inc(FRunIndex);
  end
  else
  begin
    FIsRunning := False;
    FRunEntries := nil;
  end;
end;

// Is called when the loop is entered from above
function TForEachBlock.Notify(const Notification: WideString;
  Parameter: OleVariant): OleVariant;
begin
  Result := False;
  if SameText(Notification, 'Reset') then
    FIsRunning := False;
end;

function TForEachBlock.Get_Caption: WideString;
begin
  Result := Format('%s %s in %s', [stdFOREACHCaption, FVarname,
    EntriesCaption]);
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
