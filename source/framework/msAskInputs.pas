(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Dialog which asks for the inputs of a program before the start. It is created
from their descriptions and shows the values of the last run. Passwords which are
not stored are asked for too. The dialog of extension commands is created the
same way.
-----------------------------------------------------------------------------*)

unit msAskInputs;

interface

uses
  System.SysUtils, System.Classes, System.Types, System.UITypes,
  Vcl.Controls, Vcl.Forms, Vcl.StdCtrls, Vcl.ExtCtrls, Vcl.Dialogs, msInputs, msProgram, msExtensionCommand,
  msExtensions, msLanguage;

type
  TInputField = record
    Input: TInputDescription;
    Control: TWinControl; // edit, combo box or check box
    Original: string; // extension command: parameter, empty = result
  end;

  TFormAskInputs = class(TLocalizedForm)
    sbInputs: TScrollBox;
    pnButtons: TPanel;
    btStart: TButton;
    btCancel: TButton;
    btDefaults: TButton;
    procedure btStartClick(Sender: TObject);
    procedure btDefaultsClick(Sender: TObject);
  private
    FFields: TArray<TInputField>;
    FDir: string; // start of relative paths
    procedure CreateFields(const AInputs: TArray<TInputDescription>;
      const AText: string = '');
    procedure SelectPathClick(Sender: TObject);
    procedure CheckBoxTextClick(Sender: TObject);
    function GetText(const AField: TInputField): string;
    procedure SetText(const AField: TInputField; const AText: string);
  end;

// Sets InputValues of the program. False: the program must not be started
function AskInputs(AProgram: TProgram): Boolean;
// Dialog of an extension command. ADir: start of relative paths
function EditExtensionCommand(ACommand: TExtensionCommand;
  AExtension: TExtensionDescription; const ADir: string): Boolean;
// Values for a later start. AValues: NAME=value, only those which differ from the
// default. ADir: start of relative paths
function EditInputs(const AInputs: TArray<TInputDescription>;
  const ADir: string; var AValues: TArray<string>): Boolean;
// False: the user does not want to store a missing password
function AskMissingSecrets(AProgram: TProgram): Boolean;
// A new program does not get the values of the previous one
procedure ForgetUnsavedInputs;

implementation

{$R *.dfm}

uses
  System.StrUtils, System.Math, System.Variants, Winapi.Windows, msUtils,
  msVarHandler, msGlobals, msScriptFormat, msSecrets, msStoreSecret, msRun, msStorage;

resourcestring
  stdSelectFolder = 'Select folder';
  stdSelectFile = 'Select file';
  stdExtensionOk = 'Ok';
  stdExtensionPassword = 'Name of the stored password';
  stdExtensionResults = 'Results: enter the names of the variables in which ' +
    'they are saved.';

const
  itTrue = 'true';
  itFalse = 'false';

var
  // values of a program without a file
  UnsavedInputs: TStringList;

{ Values of the last run }

function GetInputsSection(const AFilename: string): string;
const
  Prefix = 'Inputs\';
  MaxLength = 255; // of a registry key
var
  Filename: string;
begin
  Filename := AFilename;
  // the stick can have another drive letter tomorrow
  if IsPortable then
    Filename := ExtractRelativePath(ExtractFilePath(ParamStr(0)),
      ExpandFileName(Filename));
  // a backslash would begin a new key
  Result := AnsiLowerCase(Filename).Replace('\', '/');
  Result := Prefix + Copy(Result, Max(1, Length(Result) - MaxLength + 1),
    MaxLength);
end;

procedure LoadLastInputs(const AFilename: string; AValues: TStrings);
var
  Section, S: string;
  Value: OleVariant;
begin
  AValues.Clear;
  if AFilename = '' then
  begin
    AValues.Assign(UnsavedInputs);
    Exit;
  end;
  Section := GetInputsSection(AFilename);
  for S in SettingNames(Section) do
  begin
    Value := ReadSetting(Section, S, Null);
    if VarIsStr(Value) then
      AValues.Add(S + '=' + VarToStr(Value));
  end;
end;

procedure SaveLastInputs(const AFilename: string; AValues: TStrings);
var
  Section: string;
  I: Integer;
begin
  if AFilename = '' then
  begin
    UnsavedInputs.Assign(AValues);
    Exit;
  end;
  Section := GetInputsSection(AFilename);
  try
    DeleteSettings(Section);
    for I := 0 to AValues.Count - 1 do
      WriteSetting(Section, AValues.Names[I], AValues.ValueFromIndex[I]);
  except
    // for example a write-protected stick: the script should run nevertheless
    on EInOutError do;
  end;
end;

procedure ForgetUnsavedInputs;
begin
  UnsavedInputs.Clear;
end;

{ Check }

// The value of variables is only known at the start
procedure CheckText(const AInput: TInputDescription; const AText: string);
begin
  if not AText.Contains('%') then
    ConvertInput(AInput, AText, '');
end;

function IsValidText(const AInput: TInputDescription;
  const AText: string): Boolean;
begin
  try
    CheckText(AInput, AText);
    Result := True;
  except
    on EInputError do
      Result := False;
  end;
end;

function IsDefault(const AInput: TInputDescription;
  const AText: string): Boolean;
begin
  Result := AInput.HasDefault and ((AText = AInput.Default) or
    ((AInput.Values <> nil) or (AInput.DataType = itBool)) and
    SameText(AText, AInput.Default));
end;

// A field with one line would lose the others
procedure ShowAllLines(var AInput: TInputDescription; const AText: string);
begin
  if AInput.IsInput and (AInput.DataType = itText) and (AInput.Values = nil) and
    AText.Contains(#10) then
    AInput.DataType := itLines;
end;

function AskInputs(AProgram: TProgram): Boolean;
var
  Form: TFormAskInputs;
  Inputs: TArray<TInputDescription>;
  D: TInputDescription;
  Field: TInputField;
  Values: TStringList;
  I: Integer;
  S: string;
begin
  AProgram.InputValues.Clear;
  Inputs := nil;
  try
    for D in AProgram.GetInputs do
      if D.IsInput then
        Inputs := Inputs + [D];
  except
    on EInputError do
      Exit(True); // Execute reports the error
  end;
  if Inputs = nil then
    Exit(True);
  // otherwise the error would only be reported after the dialog
  if not AProgram.CheckSyntax then
    Exit(False);

  Values := TStringList.Create;
  Form := TFormAskInputs.Create(nil);
  try
    Form.FDir := '';
    if AProgram.Filename <> '' then
      Form.FDir := ExtractFileDir(AProgram.Filename);
    LoadLastInputs(AProgram.Filename, Values);
    for I := 0 to High(Inputs) do
    begin
      ShowAllLines(Inputs[I], Inputs[I].Default);
      ShowAllLines(Inputs[I], Values.Values[Inputs[I].Name]);
    end;
    Form.CreateFields(Inputs);
    for Field in Form.FFields do
    begin
      I := Values.IndexOfName(Field.Input.Name);
      // the description can have changed since the last run
      if (I >= 0) and IsValidText(Field.Input, Values.ValueFromIndex[I]) then
        Form.SetText(Field, Values.ValueFromIndex[I]);
    end;

    // begin with the first value that is missing
    for Field in Form.FFields do
      if not Field.Input.HasDefault and (Form.GetText(Field) = '') then
      begin
        Form.ActiveControl := Field.Control;
        Break;
      end;

    Result := Form.ShowModal = mrOk;
    if not Result then
      Exit;

    // Only different values, so that a new default value of the program is
    // used at the next start
    Values.Clear;
    for Field in Form.FFields do
    begin
      S := Form.GetText(Field);
      if not IsDefault(Field.Input, S) then
        Values.Add(Field.Input.Name + '=' + S);
    end;
    SaveLastInputs(AProgram.Filename, Values);
    AProgram.InputValues.Assign(Values);
    AProgram.InputDir := Form.FDir;
  finally
    Form.Free;
    Values.Free;
  end;
end;

function EditExtensionCommand(ACommand: TExtensionCommand;
  AExtension: TExtensionDescription; const ADir: string): Boolean;
var
  Form: TFormAskInputs;
  D, Field: TInputDescription;
  Fields: TArray<TInputDescription>;
  P: TNamePair;
  Values, Results: TNamePairs;
  I: Integer;
  S: string;
begin
  // passwords and results are texts too, in the order: inputs, passwords, results
  Fields := nil;
  for D in AExtension.LocalItems do
    if D.IsInput then
    begin
      Field := D;
      ShowAllLines(Field, D.Default);
      for P in ACommand.Values do
        if SameText(P.Key, ParamOriginal(D)) then
          ShowAllLines(Field, P.Value);
      Fields := Fields + [Field];
    end;
  for D in AExtension.LocalItems do
    if D.IsSecret then
    begin
      Field := D;
      Field.DataType := itText;
      Field.HasDefault := True;
      Field.Default := D.StoredName;
      if Field.Description = '' then
        Field.Description := stdExtensionPassword
      else
        Field.Description := stdExtensionPassword + ': ' + D.Description;
      Fields := Fields + [Field];
    end;
  for D in AExtension.LocalItems do
    if D.IsResult then
    begin
      Field := D;
      Field.DataType := itText;
      Field.HasDefault := True;
      Fields := Fields + [Field];
    end;

  Form := TFormAskInputs.Create(nil);
  try
    Form.Caption := AExtension.Name;
    Form.btStart.Caption := stdExtensionOk;
    Form.FDir := ADir;
    Form.CreateFields(Fields, AExtension.LocalText);
    for I := 0 to High(Form.FFields) do
    begin
      D := Form.FFields[I].Input;
      if D.IsResult then
      begin
        for P in ACommand.Results do
          if SameText(P.Key, D.Name) then
            Form.SetText(Form.FFields[I], P.Value);
        Continue;
      end;
      Form.FFields[I].Original := ParamOriginal(D);
      for P in ACommand.Values do
        if SameText(P.Key, Form.FFields[I].Original) then
          Form.SetText(Form.FFields[I], P.Value);
    end;

    Result := Form.ShowModal = mrOk;
    if not Result then
      Exit;
    // only different values, so a new default value of the extension is used
    Values := nil;
    Results := nil;
    for I := 0 to High(Form.FFields) do
    begin
      D := Form.FFields[I].Input;
      S := Form.GetText(Form.FFields[I]);
      if IsDefault(D, S) then
        Continue;
      if D.IsResult then
        Results := Results + [TNamePair.Create(D.Name, S)]
      else
      begin
        if MatchStr(D.DataType, [itFile, itFolder]) then
          S := ResolvePath(S, ADir);
        Values := Values + [TNamePair.Create(Form.FFields[I].Original, S)];
      end;
    end;
    ACommand.Values := Values;
    ACommand.Results := Results;
  finally
    Form.Free;
  end;
end;

function EditInputs(const AInputs: TArray<TInputDescription>;
  const ADir: string; var AValues: TArray<string>): Boolean;
var
  Form: TFormAskInputs;
  Inputs: TArray<TInputDescription>;
  Field: TInputField;
  Values: TStringList;
  I: Integer;
  S: string;
begin
  Values := TStringList.Create;
  Form := TFormAskInputs.Create(nil);
  try
    Values.AddStrings(AValues);
    Inputs := Copy(AInputs);
    for I := 0 to High(Inputs) do
    begin
      ShowAllLines(Inputs[I], Inputs[I].Default);
      ShowAllLines(Inputs[I], Values.Values[Inputs[I].Name]);
    end;
    Form.btStart.Caption := stdExtensionOk;
    Form.FDir := ADir;
    Form.CreateFields(Inputs);
    for Field in Form.FFields do
    begin
      I := Values.IndexOfName(Field.Input.Name);
      if I >= 0 then
        Form.SetText(Field, Copy(Values[I], Length(Values.Names[I]) + 2));
    end;

    Result := Form.ShowModal = mrOk;
    if not Result then
      Exit;
    AValues := nil;
    for Field in Form.FFields do
    begin
      S := Form.GetText(Field);
      if not IsDefault(Field.Input, S) then
        AValues := AValues + [Field.Input.Name + '=' + S];
    end;
  finally
    Form.Free;
    Values.Free;
  end;
end;

function AskMissingSecrets(AProgram: TProgram): Boolean;
var
  Secrets: TArray<TInputDescription>;
  D: TInputDescription;
  Secret: TSecret;
begin
  Result := True;
  Secrets := nil;
  try
    for D in AProgram.GetInputs do
      if D.IsSecret and not D.Optional and
        not ReadSecret(D.StoredName, Secret) then
        Secrets := Secrets + [D];
  except
    on Exception do
      Exit; // Execute reports the error
  end;
  if Secrets = nil then
    Exit;
  if not AProgram.CheckSyntax then
    Exit(False);
  for D in Secrets do
    // the same password can be used twice
    if not IsSecretStored(D.StoredName) and
      not DlgMissingSecret(D, AProgram.Filename) then
      Exit(False);
end;

{ TFormAskInputs }

procedure TFormAskInputs.CreateFields(const AInputs
  : TArray<TInputDescription>; const AText: string);
var
  Keys: string; // letters in use

  // Name with a letter for the Alt key
  function GetCaption(const AName: string): string;
  var
    I: Integer;
  begin
    for I := 1 to Length(AName) do
      if CharInSet(UpCase(AName[I]), ['A' .. 'Z']) and
        not Keys.Contains(UpCase(AName[I])) then
      begin
        Keys := Keys + UpCase(AName[I]);
        Exit(Copy(AName, 1, I - 1) + '&' + Copy(AName, I));
      end;
    Result := AName;
  end;

  procedure AddText(const AValue: string; var ATop: Integer);
  var
    Text: TLabel;
  begin
    Text := TLabel.Create(Self);
    Text.Parent := sbInputs;
    Text.ShowAccelChar := False;
    Text.WordWrap := True;
    Text.SetBounds(ScaleValue(16), ATop, ClientWidth - 2 * ScaleValue(16),
      Text.Height);
    Text.Caption := AValue;
    ATop := ATop + Text.Height + ScaleValue(12);
  end;

  function IsCheckBox(const AInput: TInputDescription): Boolean;
  begin
    // a check box cannot show that the value is missing
    Result := (AInput.DataType = itBool) and AInput.HasDefault and
      MatchText(AInput.Default, [itTrue, itFalse]);
  end;

  function CreateControl(const AInput: TInputDescription; ALeft, ATop,
    AWidth: Integer): TWinControl;
  var
    Combo: TComboBox;
    CheckBox: TCheckBox;
    Button: TButton;
    Memo: TMemo;
    S: string;
  begin
    if IsCheckBox(AInput) then
    begin
      CheckBox := TCheckBox.Create(Self);
      CheckBox.Parent := sbInputs;
      CheckBox.SetBounds(ALeft, ATop + ScaleValue(2), ScaleValue(17),
        ScaleValue(17));
      Exit(CheckBox);
    end;

    if (AInput.Values <> nil) or (AInput.DataType = itBool) then
    begin
      Combo := TComboBox.Create(Self);
      Combo.Parent := sbInputs;
      Combo.Style := csDropDownList;
      Combo.SetBounds(ALeft, ATop, AWidth, Combo.Height);
      if AInput.Values <> nil then
        for S in AInput.Values do
          Combo.Items.Add(S)
      else
      begin
        Combo.Items.Add(itTrue);
        Combo.Items.Add(itFalse);
      end;
      Exit(Combo);
    end;

    if AInput.DataType = itLines then
    begin
      Memo := TMemo.Create(Self);
      Memo.Parent := sbInputs;
      Memo.WordWrap := False;
      Memo.ScrollBars := ssBoth;
      Memo.SetBounds(ALeft, ATop, AWidth, ScaleValue(81));
      Exit(Memo);
    end;

    Result := TEdit.Create(Self);
    Result.Parent := sbInputs;
    if MatchStr(AInput.DataType, [itFile, itFolder]) then
    begin
      AWidth := AWidth - ScaleValue(29);
      Button := TButton.Create(Self);
      Button.Parent := sbInputs;
      Button.SetBounds(ALeft + AWidth + ScaleValue(4), ATop, ScaleValue(25),
        Result.Height);
      Button.Caption := '...';
      Button.Tag := Length(FFields);
      Button.OnClick := SelectPathClick;
    end
    else if AInput.DataType = itNumber then
      AWidth := ScaleValue(100);
    Result.SetBounds(ALeft, ATop, AWidth, Result.Height);
  end;

var
  D: TInputDescription;
  Field: TInputField;
  Lb: TLabel;
  Margin, FieldLeft, Y, H, TextLeft, MaxHeight: Integer;
  HasDefaults, HasResults: Boolean;
  Area: TRect;
  Main: TForm;
begin
  Keys := 'D'; // default values
  Margin := ScaleValue(16);
  FieldLeft := 0;
  Canvas.Font := Font;
  for D in AInputs do
    FieldLeft := Max(FieldLeft, Canvas.TextWidth(D.Name));
  FieldLeft := Margin + EnsureRange(FieldLeft, ScaleValue(60),
    ScaleValue(180)) + ScaleValue(16);

  HasDefaults := False;
  Y := Margin;
  if AText <> '' then
    AddText(AText, Y);
  HasResults := False;
  for D in AInputs do
  begin
    if D.IsResult and not HasResults then
    begin
      HasResults := True;
      AddText(stdExtensionResults, Y);
    end;
    HasDefaults := HasDefaults or D.HasDefault and not D.IsResult;
    Field.Input := D;
    Lb := TLabel.Create(Self);
    Lb.Parent := sbInputs;
    Lb.AutoSize := False;
    Lb.EllipsisPosition := epEndEllipsis;
    Lb.SetBounds(Margin, Y + ScaleValue(4), FieldLeft - Margin -
      ScaleValue(8), ScaleValue(15));
    Lb.Caption := GetCaption(D.Name);
    Lb.Hint := D.Name;
    Lb.ShowHint := True;

    Field.Control := CreateControl(D, FieldLeft, Y, ClientWidth - FieldLeft -
      Margin);
    Lb.FocusControl := Field.Control;
    H := Max(Field.Control.Height, ScaleValue(21));

    if D.Description <> '' then
    begin
      TextLeft := FieldLeft;
      if Field.Control is TCheckBox then
        TextLeft := FieldLeft + ScaleValue(20) // behind the box
      else
        H := H + ScaleValue(4);
      Lb := TLabel.Create(Self);
      Lb.Parent := sbInputs;
      Lb.ShowAccelChar := False;
      Lb.WordWrap := True;
      Lb.Width := ClientWidth - TextLeft - Margin;
      Lb.Caption := D.Description;
      Lb.Left := TextLeft;
      if Field.Control is TCheckBox then
      begin
        Lb.Top := Y + ScaleValue(4);
        Lb.Tag := Length(FFields);
        Lb.OnClick := CheckBoxTextClick;
        H := Max(H, ScaleValue(4) + Lb.Height);
      end
      else
      begin
        Lb.Top := Y + H;
        H := H + Lb.Height;
      end;
    end;
    Y := Y + H + ScaleValue(12);

    FFields := FFields + [Field];
    SetText(Field, D.Default);
  end;
  btDefaults.Enabled := HasDefaults;

  // scroll only if the screen is too small
  Main := Application.MainForm;
  Area := Main.Monitor.WorkareaRect;
  MaxHeight := MulDiv(Area.Height, 8, 10) - pnButtons.Height;
  if Y > MaxHeight then
    ClientWidth := ClientWidth + GetSystemMetrics(SM_CXVSCROLL);
  sbInputs.VertScrollBar.Range := Y;
  // the description below the active field remains visible
  sbInputs.VertScrollBar.Margin := ScaleValue(24);
  ClientHeight := Min(Y, MaxHeight) + pnButtons.Height;

  // poMainFormCenter would allow that the buttons are below the screen
  Left := EnsureRange(Main.Left + (Main.Width - Width) div 2, Area.Left,
    Max(Area.Left, Area.Right - Width));
  Top := EnsureRange(Main.Top + (Main.Height - Height) div 2, Area.Top,
    Max(Area.Top, Area.Bottom - Height));
end;

function TFormAskInputs.GetText(const AField: TInputField): string;
begin
  if AField.Control is TCheckBox then
    Result := IfThen(TCheckBox(AField.Control).Checked, itTrue, itFalse)
  else if AField.Control is TComboBox then
    Result := TComboBox(AField.Control).Text
  else
  begin
    Result := TCustomEdit(AField.Control).Text;
    if not MatchStr(AField.Input.DataType, [itText, itLines]) then
      Result := Trim(Result);
  end;
end;

procedure TFormAskInputs.SetText(const AField: TInputField;
  const AText: string);
var
  Combo: TComboBox;
begin
  if AField.Control is TCheckBox then
    TCheckBox(AField.Control).Checked := SameText(AText, itTrue)
  else if AField.Control is TComboBox then
  begin
    Combo := TComboBox(AField.Control);
    Combo.ItemIndex := IndexText(AText, Combo.Items.ToStringArray);
    // default value with a variable
    if (Combo.ItemIndex < 0) and (AText <> '') then
      Combo.ItemIndex := Combo.Items.Add(AText);
  end
  else
    TCustomEdit(AField.Control).Text := AText;
end;

procedure TFormAskInputs.SelectPathClick(Sender: TObject);
var
  Field: TInputField;
  Dialog: TFileOpenDialog;
  Path: string;
begin
  Field := FFields[TButton(Sender).Tag];
  Path := ResolvePath(Varhandler.ReplaceVarsInString(GetText(Field)), FDir);
  Dialog := TFileOpenDialog.Create(nil);
  try
    if Field.Input.DataType = itFolder then
    begin
      Dialog.Title := stdSelectFolder;
      Dialog.Options := [fdoPickFolders, fdoForceFileSystem];
      Dialog.DefaultFolder := Path;
    end
    else
    begin
      // the program can also create the file
      Dialog.Title := stdSelectFile;
      Dialog.Options := [fdoForceFileSystem];
      Dialog.DefaultFolder := ExtractFileDir(Path);
      Dialog.FileName := ExtractFileName(Path);
    end;
    if not System.SysUtils.DirectoryExists(Dialog.DefaultFolder) then
      Dialog.DefaultFolder := FDir;
    if Dialog.Execute(Handle) then
      SetText(Field, Dialog.FileName);
  finally
    Dialog.Free;
  end;
end;

procedure TFormAskInputs.CheckBoxTextClick(Sender: TObject);
var
  CheckBox: TCheckBox;
begin
  CheckBox := TCheckBox(FFields[TLabel(Sender).Tag].Control);
  CheckBox.SetFocus;
  CheckBox.Checked := not CheckBox.Checked;
end;

procedure TFormAskInputs.btDefaultsClick(Sender: TObject);
var
  Field: TInputField;
begin
  // inputs without a default value keep their text
  for Field in FFields do
    if Field.Input.HasDefault and not Field.Input.IsResult then
      SetText(Field, Field.Input.Default);
end;

procedure TFormAskInputs.btStartClick(Sender: TObject);
var
  Field: TInputField;
  S: string;
begin
  for Field in FFields do
    try
      S := GetText(Field);
      if (S = '') and not Field.Input.HasDefault then
        raise EInputError.CreateIndex(Field.Input.Index,
          Format(stdErrInputMissing, [Field.Input.Name]));
      if IsDefault(Field.Input, S) then
        Continue;
      if Field.Input.IsInput then
        CheckText(Field.Input, S)
      else if Field.Input.IsSecret then
        CheckSecretName(S)
      else if not IsName(S) then
        raise EInputError.CreateIndex(-1, Format(stdErrInputName, [S]));
    except
      on E: Exception do
      begin
        ModalResult := mrNone;
        MessageDlg(E.Message, mtInformation, [mbOK], 0);
        Field.Control.SetFocus;
        Exit;
      end;
    end;
end;

initialization
  UnsavedInputs := TStringList.Create;

finalization
  UnsavedInputs.Free;

end.
