(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Dialog for the command "run"
-----------------------------------------------------------------------------*)

unit msEditRun;

interface

uses
  System.SysUtils, System.Classes, System.Types, System.UITypes,
  Vcl.Controls, Vcl.Forms, Vcl.StdCtrls, Vcl.Dialogs, Vcl.Menus, msRun, msLanguage;

type
  TFormEditRun = class(TLocalizedForm)
    lbFilename: TLabel;
    edFilename: TEdit;
    btBrowse: TButton;
    btOpen: TButton;
    lbInputs: TLabel;
    mmInputs: TMemo;
    lbResults: TLabel;
    mmResults: TMemo;
    btInsert: TButton;
    btOk: TButton;
    btCancel: TButton;
    pmInsert: TPopupMenu;
    procedure btBrowseClick(Sender: TObject);
    procedure btOpenClick(Sender: TObject);
    procedure btInsertClick(Sender: TObject);
    procedure btOkClick(Sender: TObject);
  private
    function GetFilename: string; // without variables
    procedure InsertClick(Sender: TObject);
  end;

function DlgEditRun(M: TRunCommand): Boolean;

// Inputs and results as text, one per line. AKind is part of the error message
function PairsToText(const APairs: TNamePairs): string;
function TextToPairs(ALines: TStrings; const AKind: string): TNamePairs;
function HasLineBreak(const APairs: TNamePairs): Boolean;

resourcestring
  stdEditRunValue = 'value';
  stdEditRunVariable = 'variable';

implementation

{$R *.dfm}

uses
  System.StrUtils, Winapi.Windows, Winapi.ShellAPI, msGlobals, msInputs,
  msDescribe, msScriptFormat;

resourcestring
  stdEditRunNoFile = 'Enter the name of the script.';
  stdEditRunLine = 'Expected: NAME=%s instead of "%s"';
  stdEditRunNotFound = 'The script "%s" does not exist.';
  stdEditRunNothing = 'The script does not describe any other inputs or results.';
  stdEditRunInput = 'Input %s';
  stdEditRunInputRequired = 'Input %s (required)';
  stdEditRunResult = 'Result %s';
  stdEditRunKeep = 'Keep the settings anyway?';

// Spaces at the beginning or end are only kept in quotes
function PairsToText(const APairs: TNamePairs): string;
var
  P: TNamePair;
  S: string;
begin
  Result := '';
  for P in APairs do
  begin
    S := P.Value;
    if (S <> Trim(S)) or (S.StartsWith('"') and S.EndsWith('"')) then
      S := '"' + S + '"';
    Result := Result + P.Key + '=' + S + sLineBreak;
  end;
end;

function TextToPairs(ALines: TStrings; const AKind: string): TNamePairs;
var
  Line, Name, Value: string;
  I: Integer;
begin
  Result := nil;
  for Line in ALines do
  begin
    if Trim(Line) = '' then
      Continue;
    I := Pos('=', Line);
    Name := Trim(Copy(Line, 1, I - 1));
    Value := Trim(Copy(Line, I + 1));
    if (I = 0) or not IsName(Name) then
      raise EInputError.CreateIndex(-1, Format(stdEditRunLine, [AKind,
        Trim(Line)]));
    if (Length(Value) >= 2) and Value.StartsWith('"') and Value.EndsWith('"')
    then
      Value := Copy(Value, 2, Length(Value) - 2);
    Result := Result + [TNamePair.Create(Name, Value)];
  end;
end;

function HasLineBreak(const APairs: TNamePairs): Boolean;
var
  P: TNamePair;
begin
  Result := False;
  for P in APairs do
    Result := Result or (P.Value.IndexOfAny([#10, #13]) >= 0);
end;

function HasName(const APairs: TNamePairs; const AName: string): Boolean;
var
  P: TNamePair;
begin
  Result := False;
  for P in APairs do
    Result := Result or SameText(P.Key, AName);
end;

function DlgEditRun(M: TRunCommand): Boolean;
var
  Form: TFormEditRun;
begin
  Form := TFormEditRun.Create(nil);
  try
    Form.edFilename.Text := M.Filename;
    Form.mmInputs.Lines.Text := PairsToText(M.Inputs);
    Form.mmResults.Lines.Text := PairsToText(M.Results);
    // only possible in the old format, one line per value would change it
    Form.mmInputs.Enabled := not HasLineBreak(M.Inputs);
    Form.lbInputs.Enabled := Form.mmInputs.Enabled;

    Result := Form.ShowModal = mrOk;
    if not Result then
      Exit;
    M.Filename := Trim(Form.edFilename.Text);
    if Form.mmInputs.Enabled then
      M.Inputs := TextToPairs(Form.mmInputs.Lines, stdEditRunValue);
    M.Results := TextToPairs(Form.mmResults.Lines, stdEditRunVariable);
  finally
    Form.Free;
  end;
end;

function TFormEditRun.GetFilename: string;
begin
  Result := Varhandler.ReplaceVarsInString(Trim(edFilename.Text));
end;

procedure TFormEditRun.btBrowseClick(Sender: TObject);
var
  Dialog: TOpenDialog;
begin
  Dialog := TOpenDialog.Create(nil);
  try
    Dialog.Filter := 'Make Studio (*.ms;*.jmk)|*.ms;*.jmk|*.*|*.*';
    Dialog.Options := [ofFileMustExist, ofHideReadOnly, ofEnableSizing];
    Dialog.FileName := GetFilename;
    if Dialog.Execute(Handle) then
      edFilename.Text := Dialog.FileName;
  finally
    Dialog.Free;
  end;
end;

procedure TFormEditRun.btOpenClick(Sender: TObject);
begin
  if FileExists(GetFilename) then
    ShellExecute(Handle, 'open', PChar(Application.ExeName),
      PChar('"' + GetFilename + '"'), nil, SW_SHOW)
  else
    MessageDlg(Format(stdEditRunNotFound, [GetFilename]), mtInformation,
      [mbOK], 0);
end;

// Menu with the inputs and results of the script which are not used yet
procedure TFormEditRun.btInsertClick(Sender: TObject);
var
  D: TInputDescription;
  Item: TMenuItem;
  Text: string;
  P: TPoint;
begin
  pmInsert.Items.Clear;
  try
    if not FileExists(GetFilename) then
      raise Exception.CreateFmt(stdEditRunNotFound, [GetFilename]);
    for D in ReadInputs(GetFilename) do
    begin
      if D.IsSecret then
        Continue; // the script reads it itself
      if D.IsResult then
        Text := stdEditRunResult
      else if D.HasDefault then
        Text := stdEditRunInput
      else
        Text := stdEditRunInputRequired;
      if D.IsResult then
      begin
        if HasName(TextToPairs(mmResults.Lines, stdEditRunVariable), D.Name)
        then
          Continue;
      end
      else if not mmInputs.Enabled or
        HasName(TextToPairs(mmInputs.Lines, stdEditRunValue), D.Name) then
        Continue;
      Item := TMenuItem.Create(pmInsert);
      Item.AutoHotkeys := maManual;
      Item.Caption := (Format(Text, [D.Name]) + IfThen(D.Description <> '',
        ': ' + D.Description)).Replace('&', '&&');
      Item.Hint := D.Name;
      Item.Tag := Ord(D.IsResult);
      Item.OnClick := InsertClick;
      pmInsert.Items.Add(Item);
    end;
    if pmInsert.Items.Count = 0 then
      raise Exception.Create(stdEditRunNothing);
  except
    on E: Exception do
    begin
      MessageDlg(E.Message, mtInformation, [mbOK], 0);
      Exit;
    end;
  end;
  P := btInsert.ClientToScreen(Point(0, btInsert.Height));
  pmInsert.Popup(P.X, P.Y);
end;

procedure TFormEditRun.InsertClick(Sender: TObject);
var
  Name: string;
  Memo: TMemo;
begin
  Name := TMenuItem(Sender).Hint;
  if TMenuItem(Sender).Tag = 0 then
  begin
    Memo := mmInputs;
    Memo.Lines.Add(Name + '=');
  end
  else
  begin
    Memo := mmResults;
    Memo.Lines.Add(Name + '=' + Name);
  end;
  // the value can be entered at once
  Memo.SetFocus;
  Memo.SelStart := Length(TrimRight(Memo.Text));
end;

procedure TFormEditRun.btOkClick(Sender: TObject);

  procedure Stop(const AMessage: string; AControl: TWinControl);
  begin
    MessageDlg(AMessage, mtInformation, [mbOK], 0);
    ModalResult := mrNone;
    AControl.SetFocus;
  end;

var
  Inputs, Results: TNamePairs;
  Control: TWinControl;
begin
  if Trim(edFilename.Text) = '' then
  begin
    Stop(stdEditRunNoFile, edFilename);
    Exit;
  end;
  Control := mmInputs;
  Inputs := nil;
  try
    if mmInputs.Enabled then
      Inputs := TextToPairs(mmInputs.Lines, stdEditRunValue);
    Control := mmResults;
    Results := TextToPairs(mmResults.Lines, stdEditRunVariable);
  except
    on E: EInputError do
    begin
      Stop(E.Message, Control);
      Exit;
    end;
  end;

  // the script can be changed later, so this is only a warning
  if mmInputs.Enabled and FileExists(GetFilename) then
    try
      CheckRunNames(GetFilename, ReadInputs(GetFilename), Inputs, Results);
    except
      on E: Exception do
        if MessageDlg(E.Message + sLineBreak + sLineBreak + stdEditRunKeep,
          mtConfirmation, [mbYes, mbNo], 0) <> mrYes then
          ModalResult := mrNone;
    end;
end;

end.
