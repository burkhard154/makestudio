(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

JSON in variables. The variable contains text, so plugins do not have to know
about it. A text is JSON if all of it is one JSON object or one JSON list.
-----------------------------------------------------------------------------*)

unit msJson;

interface

uses
  System.SysUtils, System.JSON;

type
  // A value read from JSON. Numbers with decimals are text with a point, this
  // does not depend on the language of Windows. IsNumber: compare as number
  TJsonItem = record
    Value: OleVariant;
    IsNumber: Boolean;
  end;

  EJsonPath = class(Exception);

// nil if AText is not a JSON object or list. The caller has to free the result
function ParseJson(const AText: string): TJSONValue;
// A list of texts gets one line per entry, like all lists. It stays JSON if this
// would change an entry, like other lists and objects
function GetJsonItem(AValue: TJSONValue): TJsonItem;
// "files.0.name", nil if it does not exist
function FindJsonPath(AValue: TJSONValue; const APath: string): TJSONValue;
// The entries of a list, an object is one entry. False: AText is not JSON
function GetJsonEntries(const AText: string; out AEntries: TArray<TJsonItem>)
  : Boolean;
function TextToItem(const AText: string): TJsonItem;
// Only numbers like in JSON: 5, -1.5, 1e3
function TryJsonNumber(const AText: string; out ANumber: Double): Boolean;

resourcestring
  stdErrJsonPath = '"%s" does not exist, "%s" has no value "%s"';

implementation

uses
  System.StrUtils, System.Variants;

function ParseJson(const AText: string): TJSONValue;
var
  S: string;
begin
  Result := nil;
  S := Trim(AText);
  // is called for every text, so do not start the parser without need
  if not(S.StartsWith('{') and S.EndsWith('}') or S.StartsWith('[') and
    S.EndsWith(']')) then
    Exit;
  Result := TJSONObject.ParseJSONValue(S);
end;

function TextToItem(const AText: string): TJsonItem;
begin
  Result.Value := AText;
  Result.IsNumber := False;
end;

function GetJsonItem(AValue: TJSONValue): TJsonItem;
var
  Entry: TJSONValue;
  Number: Integer;
  LongNumber: Int64;
  List: string;
  Json: TJSONValue;
begin
  if AValue is TJSONNull then
    Exit(TextToItem(''));
  if AValue is TJSONBool then
  begin
    Result.Value := TJSONBool(AValue).AsBoolean;
    Result.IsNumber := False;
    Exit;
  end;
  // is a descendant of TJSONString
  if AValue is TJSONNumber then
  begin
    if TryStrToInt(AValue.Value, Number) then
      Result.Value := Number
    else if TryStrToInt64(AValue.Value, LongNumber) then
      Result.Value := LongNumber
    else
      Result.Value := AValue.Value;
    Result.IsNumber := True;
    Exit;
  end;
  if AValue is TJSONString then
    Exit(TextToItem(AValue.Value));

  if AValue is TJSONArray then
  begin
    List := '';
    for Entry in TJSONArray(AValue) do
    begin
      if (Entry.ClassType <> TJSONString) or
        (Entry.Value.IndexOfAny([#10, #13]) >= 0) or (Entry.Value = '') or
        (Entry.Value <> Trim(Entry.Value)) then
        Exit(TextToItem(AValue.ToString));
      List := List + IfThen(List <> '', sLineBreak) + Entry.Value;
    end;
    // one entry which looks like JSON itself
    Json := ParseJson(List);
    if Json <> nil then
    begin
      Json.Free;
      List := AValue.ToString;
    end;
    Exit(TextToItem(List));
  end;
  Result := TextToItem(AValue.ToString);
end;

function FindName(AObject: TJSONObject; const AName: string): TJSONValue;
var
  Pair: TJSONPair;
begin
  Result := nil;
  for Pair in AObject do
    if Pair.JsonString.Value = AName then
      Exit(Pair.JsonValue)
    else if (Result = nil) and SameText(Pair.JsonString.Value, AName) then
      Result := Pair.JsonValue;
end;

function FindJsonPath(AValue: TJSONValue; const APath: string): TJSONValue;
var
  I, Index: Integer;
  Name, Rest: string;
  Next: TJSONValue;
begin
  // a name can contain points too, the longest one is used
  for I := Length(APath) + 1 downto 1 do
  begin
    if (I <= Length(APath)) and (APath[I] <> '.') then
      Continue;
    Name := Copy(APath, 1, I - 1);
    Rest := Copy(APath, I + 1);
    Next := nil;
    if AValue is TJSONObject then
      Next := FindName(TJSONObject(AValue), Name)
    else if (AValue is TJSONArray) and (Name <> '') and
      CharInSet(Name[1], ['0' .. '9']) and TryStrToInt(Name, Index) and
      (Index < TJSONArray(AValue).Count) then
      Next := TJSONArray(AValue).Items[Index];
    if (Next <> nil) and (I <= Length(APath)) then
      Next := FindJsonPath(Next, Rest);
    if Next <> nil then
      Exit(Next);
  end;
  Result := nil;
end;

function GetJsonEntries(const AText: string; out AEntries: TArray<TJsonItem>)
  : Boolean;
var
  Json: TJSONValue;
  I: Integer;
begin
  AEntries := nil;
  Json := ParseJson(AText);
  try
    Result := Json <> nil;
    if Json is TJSONArray then
    begin
      SetLength(AEntries, TJSONArray(Json).Count);
      for I := 0 to High(AEntries) do
        AEntries[I] := GetJsonItem(TJSONArray(Json).Items[I]);
    end
    else if Result then
      // PowerShell writes a list with one entry as an object
      AEntries := [GetJsonItem(Json)];
  finally
    Json.Free;
  end;
end;

function TryJsonNumber(const AText: string; out ANumber: Double): Boolean;
var
  C: Char;
begin
  Result := AText <> '';
  for C in AText do
    if not CharInSet(C, ['0' .. '9', '-', '+', '.', 'e', 'E']) then
      Exit(False);
  Result := Result and TryStrToFloat(AText, ANumber,
    TFormatSettings.Invariant);
end;

end.
