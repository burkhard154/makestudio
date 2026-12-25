(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Command "for each": repeats the commands up to "end" for every entry of a
variable, of a list, or for every file or folder. See doc/script-format.md.
-----------------------------------------------------------------------------*)

unit msForEach;

interface

uses
  System.SysUtils, System.Variants, msErrorHandling;

const
  // must start with "block." like all commands with begin and end
  IDFOREACHBlock = 'block.foreach';

type
  // the order is used in the files
  TForEachSource = (fsVariable, fsList, fsFiles, fsFolders);

  TForEachBlock = class(TErrorBlock)
  private
    FVarname: string;
    FSource: TForEachSource;
    FValue: string;
    FSubfolders: Boolean;
    FEntries: TArray<string>;
    // The entries are determined once, when the loop begins
    FIsRunning: Boolean;
    FRunEntries: TArray<string>;
    FRunIndex: Integer;
    function GetRunEntries: TArray<string>;
  protected
    function EditItem: WordBool; override; safecall;
    function ExecuteItem: WordBool; override; safecall;
    function Get_Caption: WideString; override; safecall;
    function Get_ParamValues(const ParamName: WideString): WideString;
      override; safecall;
    procedure Set_ParamValues(const ParamName: WideString;
      const Value: WideString); override; safecall;
    function Get_ParamNames(Index: Integer): WideString; override; safecall;
    function Get_ParamCount: Integer; override; safecall;
    function Notify(const Notification: WideString; Parameter: OleVariant)
      : OleVariant; override; safecall;
  public
    constructor CreateBlock(const ACaption: string); override;

    property Varname: string read FVarname write FVarname;
    property Source: TForEachSource read FSource write FSource;
    // name of the variable, or path with wildcards
    property Value: string read FValue write FValue;
    property Subfolders: Boolean read FSubfolders write FSubfolders;
    property Entries: TArray<string> read FEntries write FEntries;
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
  stdErrForEachVariable = 'for each: the variable "%s" does not exist';
  stdErrForEachFolder = 'for each: the folder "%s" does not exist';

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
    raise Exception.CreateFmt(stdErrForEachFolder, [Folder]);
  Found := TStringList.Create;
  try
    Search(Folder);
    Found.CustomSort(CompareNames);
    Result := Found.ToStringArray;
  finally
    Found.Free;
  end;
end;

{ TForEachBlock }

constructor TForEachBlock.CreateBlock(const ACaption: string);
begin
  inherited CreateBlock(ACaption);
  FVarname := 'ENTRY';
end;

function TForEachBlock.EditItem: WordBool;
begin
  Result := DlgEditForEach(Self);
end;

function TForEachBlock.GetRunEntries: TArray<string>;
var
  I: Integer;
  Path: string;
begin
  case FSource of
    fsVariable:
      begin
        if not VarhandlerRef.VarExists(FValue) then
          raise Exception.CreateFmt(stdErrForEachVariable, [FValue]);
        Result := SplitEntries(VarToStr(VarhandlerRef.GetVar(FValue)));
      end;
    fsList:
      begin
        Result := Copy(FEntries);
        for I := 0 to High(Result) do
          Result[I] := VarhandlerRef.ReplaceVarsInString(Result[I]);
      end;
  else
    Path := VarhandlerRef.ReplaceVarsInString(FValue);
    if IsRelativePath(Path) then
      Path := IncludeTrailingPathDelimiter
        (VarToStr(VarhandlerRef.GetVar(stdcActiveScriptDir))) + Path;
    Result := FindEntries(ExpandFileName(Path), FSource = fsFolders,
      FSubfolders);
  end;
end;

// False: no more entries, the program continues behind "end"
function TForEachBlock.ExecuteItem: WordBool;

  procedure Log(const AText: string);
  begin
    if Assigned(ProgramAddLog) then
      ProgramAddLog(AText);
  end;

begin
  if not FIsRunning then
  begin
    FRunEntries := GetRunEntries;
    FRunIndex := 0;
    FIsRunning := True;
    Log(Format(stdForEachCount, [FVarname, Length(FRunEntries)]));
  end;

  Result := FRunIndex <= High(FRunEntries);
  if Result then
  begin
    VarhandlerRef.SetVar(FVarname, FRunEntries[FRunIndex]);
    Log(Format(stdForEachValue, [FVarname, FRunEntries[FRunIndex]]));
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
  Result := Format('%s %s in %s', [stdFOREACHCaption, FVarname, S]);
end;

function TForEachBlock.Get_ParamValues(const ParamName: WideString): WideString;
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

procedure TForEachBlock.Set_ParamValues(const ParamName, Value: WideString);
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

function TForEachBlock.Get_ParamNames(Index: Integer): WideString;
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

function TForEachBlock.Get_ParamCount: Integer;
begin
  Result := 5 + Length(FEntries);
end;

end.
