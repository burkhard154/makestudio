(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Fields of the command "ai.extract": description, JSON schema for the service,
and the check of the answer. Not every service enforces the schema.
-----------------------------------------------------------------------------*)

unit msAiFields;

interface

uses
  System.SysUtils, System.JSON;

type
  TAiFieldKind = (fkText, fkNumber, fkBool, fkValues);

  TAiField = record
    Name: string;
    Kind: TAiFieldKind;
    Values: TArray<string>; // fkValues
    Description: string; // can be empty
  end;

  TAiFields = TArray<TAiField>;

// One field per line, "name: text, explanation". Raises an exception
function ParseAiFields(const ALines: TArray<string>): TAiFields;
// The caller has to free it
function CreateAiSchema(const AFields: TAiFields; AIsList: Boolean)
  : TJSONObject;
// The same for the AI, some services do not show it the schema
function DescribeAiFields(const AFields: TAiFields; AIsList: Boolean): string;
// Returns only the described fields as JSON. Raises an exception if the answer
// does not match
function CheckAiAnswer(const AFields: TAiFields; AIsList: Boolean;
  const AText: string): string;

resourcestring
  stdErrAiNoFields = '"fields:" is missing. One line per field, for example ' +
    '"title: text"';
  stdErrAiField = 'Field "%s": expected is a name and "text", "number", ' +
    '"yes/no" or the allowed values, for example "kind: error | question". ' +
    'An explanation follows after a comma';
  stdErrAiFieldName = '"%s" is not a possible name of a field. Letters, ' +
    'digits, "-" and "_" are possible';
  stdErrAiFieldTwice = 'The field "%s" is given twice';
  stdErrAiValueTwice = 'Field "%s": the value "%s" is given twice';
  stdErrAiAnswerJson = 'The answer of the AI is not the expected JSON';
  stdErrAiAnswerMissing = 'The answer of the AI does not contain the field ' +
    '"%s"';
  stdErrAiAnswerValue = 'The answer of the AI contains a wrong value for the ' +
    'field "%s"';

implementation

uses
  System.StrUtils;

const
  EntriesName = 'entries';

function ParseField(const ALine: string): TAiField;
var
  P: Integer;
  Kind, S: string;
  C: Char;
begin
  Result := Default (TAiField);
  P := Pos(':', ALine);
  if P = 0 then
    raise Exception.CreateFmt(stdErrAiField, [ALine]);
  Result.Name := Trim(Copy(ALine, 1, P - 1));
  if (Result.Name = '') or (Length(Result.Name) > 64) then
    raise Exception.CreateFmt(stdErrAiFieldName, [Result.Name]);
  // a point would be a part of the path in %NAME.field%
  for C in Result.Name do
    if not CharInSet(C, ['A' .. 'Z', 'a' .. 'z', '0' .. '9', '-', '_']) then
      raise Exception.CreateFmt(stdErrAiFieldName, [Result.Name]);

  Kind := Trim(Copy(ALine, P + 1));
  P := Pos(',', Kind);
  if P > 0 then
  begin
    Result.Description := Trim(Copy(Kind, P + 1));
    Kind := Trim(Copy(Kind, 1, P - 1));
  end;
  if SameText(Kind, 'text') then
    Result.Kind := fkText
  else if SameText(Kind, 'number') then
    Result.Kind := fkNumber
  else if SameText(Kind, 'yes/no') then
    Result.Kind := fkBool
  else if Kind.Contains('|') then
  begin
    Result.Kind := fkValues;
    for S in Kind.Split(['|']) do
    begin
      if Trim(S) = '' then
        raise Exception.CreateFmt(stdErrAiField, [ALine]);
      if IndexText(Trim(S), Result.Values) >= 0 then
        raise Exception.CreateFmt(stdErrAiValueTwice, [Result.Name, Trim(S)]);
      Result.Values := Result.Values + [Trim(S)];
    end;
  end
  else
    raise Exception.CreateFmt(stdErrAiField, [ALine]);
end;

function ParseAiFields(const ALines: TArray<string>): TAiFields;
var
  Line: string;
  Field, Other: TAiField;
begin
  Result := nil;
  for Line in ALines do
    if Trim(Line) <> '' then
    begin
      Field := ParseField(Trim(Line));
      for Other in Result do
        if SameText(Other.Name, Field.Name) then
          raise Exception.CreateFmt(stdErrAiFieldTwice, [Field.Name]);
      Result := Result + [Field];
    end;
  if Result = nil then
    raise Exception.Create(stdErrAiNoFields);
end;

// All properties are required, otherwise the services do not accept it. null:
// the AI must not invent a value which is missing
function CreateObjectSchema: TJSONObject;
begin
  Result := TJSONObject.Create;
  Result.AddPair('type', 'object');
  Result.AddPair('properties', TJSONObject.Create);
  Result.AddPair('required', TJSONArray.Create);
  Result.AddPair('additionalProperties', TJSONBool.Create(False));
end;

procedure AddProperty(ASchema: TJSONObject; const AName: string;
  AValue: TJSONObject);
begin
  (ASchema.GetValue('properties') as TJSONObject).AddPair(AName, AValue);
  (ASchema.GetValue('required') as TJSONArray).Add(AName);
end;

function CreateAiSchema(const AFields: TAiFields; AIsList: Boolean)
  : TJSONObject;
var
  Field: TAiField;
  Item, List: TJSONObject;
  Types, Values: TJSONArray;
  S: string;
begin
  Result := CreateObjectSchema;
  for Field in AFields do
  begin
    Item := TJSONObject.Create;
    case Field.Kind of
      fkText, fkNumber:
        begin
          Types := TJSONArray.Create;
          Types.Add(IfThen(Field.Kind = fkText, 'string', 'number'));
          Types.Add('null');
          Item.AddPair('type', Types);
        end;
      fkBool:
        Item.AddPair('type', 'boolean');
      fkValues:
        begin
          Item.AddPair('type', 'string');
          Values := TJSONArray.Create;
          for S in Field.Values do
            Values.Add(S);
          Item.AddPair('enum', Values);
        end;
    end;
    if Field.Description <> '' then
      Item.AddPair('description', Field.Description);
    AddProperty(Result, Field.Name, Item);
  end;
  if AIsList then
  begin
    // the root must be an object
    List := TJSONObject.Create;
    List.AddPair('type', 'array');
    List.AddPair('items', Result);
    Result := CreateObjectSchema;
    AddProperty(Result, EntriesName, List);
  end;
end;

function DescribeAiFields(const AFields: TAiFields; AIsList: Boolean): string;
var
  Field: TAiField;
  S: string;
begin
  if AIsList then
    Result := 'Reply with a JSON object with the only field "' + EntriesName +
      '". It is a list, each entry is an object with these fields:'
  else
    Result := 'Reply with a JSON object with these fields:';
  for Field in AFields do
  begin
    case Field.Kind of
      fkText:
        S := 'text, or null if it is not in the data';
      fkNumber:
        S := 'number, or null if it is not in the data';
      fkBool:
        S := 'true or false';
    else
      S := 'one of these texts: "' + string.Join('", "', Field.Values) + '"';
    end;
    Result := Result + #10'- "' + Field.Name + '": ' + S +
      IfThen(Field.Description <> '', '. ' + Field.Description);
  end;
end;

{ Answer }

function CheckValue(const AField: TAiField; AValue: TJSONValue): Boolean;
begin
  case AField.Kind of
    fkText:
      // a number is also a descendant of TJSONString
      Result := (AValue is TJSONNull) or (AValue.ClassType = TJSONString);
    fkNumber:
      Result := (AValue is TJSONNull) or (AValue is TJSONNumber);
    fkBool:
      Result := AValue is TJSONBool;
  else
    Result := (AValue.ClassType = TJSONString) and
      (IndexStr(AValue.Value, AField.Values) >= 0);
  end;
end;

function TakeObject(const AFields: TAiFields; AValue: TJSONValue): TJSONObject;
var
  Field: TAiField;
  Value: TJSONValue;
begin
  if not(AValue is TJSONObject) then
    raise Exception.Create(stdErrAiAnswerJson);
  Result := TJSONObject.Create;
  try
    for Field in AFields do
    begin
      Value := TJSONObject(AValue).GetValue(Field.Name);
      if Value = nil then
        raise Exception.CreateFmt(stdErrAiAnswerMissing, [Field.Name]);
      if not CheckValue(Field, Value) then
        raise Exception.CreateFmt(stdErrAiAnswerValue, [Field.Name]);
      Result.AddPair(Field.Name, Value.Clone as TJSONValue);
    end;
  except
    Result.Free;
    raise;
  end;
end;

// Some models put the JSON between two lines with ```
function RemoveFence(const AText: string): string;
begin
  Result := Trim(AText);
  if Result.StartsWith('```') and Result.EndsWith('```') and
    Result.Contains(#10) then
  begin
    Delete(Result, 1, Pos(#10, Result));
    Result := Trim(Copy(Result, 1, Length(Result) - 3));
  end;
end;

function CheckAiAnswer(const AFields: TAiFields; AIsList: Boolean;
  const AText: string): string;
var
  Json, List, Entry: TJSONValue;
  Item: TJSONObject;
  Answer: TJSONArray;
begin
  Json := TJSONObject.ParseJSONValue(RemoveFence(AText));
  try
    if not AIsList then
    begin
      Item := TakeObject(AFields, Json);
      try
        Exit(Item.ToString);
      finally
        Item.Free;
      end;
    end;

    List := nil;
    if Json is TJSONObject then
      List := TJSONObject(Json).GetValue(EntriesName);
    if not(List is TJSONArray) then
      raise Exception.Create(stdErrAiAnswerJson);
    Answer := TJSONArray.Create;
    try
      for Entry in TJSONArray(List) do
        Answer.AddElement(TakeObject(AFields, Entry));
      Result := Answer.ToString;
    finally
      Answer.Free;
    end;
  finally
    Json.Free;
  end;
end;

end.
