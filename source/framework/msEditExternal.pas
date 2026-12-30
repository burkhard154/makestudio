(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Dialog for the commands "program", "python" and "powershell"
-----------------------------------------------------------------------------*)

unit msEditExternal;

interface

uses
  System.SysUtils, System.Classes, System.UITypes, Vcl.Controls, Vcl.Forms,
  Vcl.StdCtrls, Vcl.ExtCtrls, Vcl.Dialogs, SynEdit, msExternal, msLanguage;

type
  TFormEditExternal = class(TLocalizedForm)
    pnFile: TPanel;
    lbFilename: TLabel;
    edFilename: TEdit;
    btBrowse: TButton;
    pnCode: TPanel;
    lbCode: TLabel;
    edCode: TSynEdit;
    pnArguments: TPanel;
    lbArguments: TLabel;
    mmArguments: TMemo;
    pnInputs: TPanel;
    lbInputs: TLabel;
    mmInputs: TMemo;
    pnResults: TPanel;
    lbResults: TLabel;
    mmResults: TMemo;
    pnVersion: TPanel;
    lbVersion: TLabel;
    edVersion: TEdit;
    cbVersion: TComboBox;
    pnMessages: TPanel;
    cbFindMessages: TCheckBox;
    pnButtons: TPanel;
    btOk: TButton;
    btCancel: TButton;
    procedure btBrowseClick(Sender: TObject);
    procedure btOkClick(Sender: TObject);
  private
    FLanguage: TExternalLanguage;
    procedure Init(M: TExternalCommand);
    procedure Save(M: TExternalCommand);
  end;

function DlgEditExternal(M: TExternalCommand): Boolean;

implementation

{$R *.dfm}

uses
  System.StrUtils, SynEditTypes, SynHighlighterPython, SynHighlighterPowerShell, msGlobals,
  msRun, msEditRun;

resourcestring
  stdEditExternalNoFile = 'Enter the name of the file.';
  stdEditExternalVersionPython = '&Python version, at least (empty: any)';
  stdEditExternalVersionPowerShell = '&PowerShell version';

const
  // in the order of the combo box
  PowerShellVersions: array [0 .. 1] of string = ('5', '7');
  Filters: array [TExternalLanguage] of string = ('*.exe|*.exe|*.*|*.*',
    'Python (*.py)|*.py|*.*|*.*', 'PowerShell (*.ps1)|*.ps1|*.*|*.*');

function DlgEditExternal(M: TExternalCommand): Boolean;
var
  Form: TFormEditExternal;
begin
  Form := TFormEditExternal.Create(nil);
  try
    Form.Init(M);
    Result := Form.ShowModal = mrOk;
    if Result then
      Form.Save(M);
  finally
    Form.Free;
  end;
end;

procedure TFormEditExternal.Init(M: TExternalCommand);
var
  I, NewHeight: Integer;
  Memo: TStrings;
begin
  FLanguage := M.Language;
  Caption := M.DefaultCaption;
  pnFile.Visible := not M.IsCode;
  pnCode.Visible := M.IsCode;
  pnArguments.Visible := FLanguage = elProgram;
  pnVersion.Visible := FLanguage <> elProgram;
  edVersion.Visible := FLanguage = elPython;
  cbVersion.Visible := FLanguage = elPowerShell;
  if FLanguage = elPython then
  begin
    lbVersion.Caption := stdEditExternalVersionPython;
    lbVersion.FocusControl := edVersion;
    edCode.Highlighter := TSynPythonSyn.Create(Self);
  end
  else
  begin
    lbVersion.Caption := stdEditExternalVersionPowerShell;
    lbVersion.FocusControl := cbVersion;
    edCode.Highlighter := TSynPowerShellSyn.Create(Self);
  end;

  edFilename.Text := M.Filename;
  edVersion.Text := M.Version;
  cbFindMessages.Checked := M.FindMessages;
  cbVersion.ItemIndex := 0;
  for I := 0 to High(PowerShellVersions) do
    if M.Version = PowerShellVersions[I] then
      cbVersion.ItemIndex := I;
  if M.IsCode then
    Memo := edCode.Lines
  else
    Memo := mmArguments.Lines;
  Memo.Clear;
  Memo.AddStrings(M.Lines);
  mmInputs.Lines.Text := PairsToText(M.Inputs);
  mmResults.Lines.Text := PairsToText(M.Results);
  // only possible in the old format, one line per value would change it
  mmInputs.Enabled := not HasLineBreak(M.Inputs);
  lbInputs.Enabled := mmInputs.Enabled;

  if M.IsCode then
    Exit;
  // only the code needs more space
  BorderStyle := bsDialog;
  NewHeight := pnFile.Height + pnInputs.Height + pnResults.Height +
    pnMessages.Height + pnButtons.Height;
  if pnArguments.Visible then
    Inc(NewHeight, pnArguments.Height);
  if pnVersion.Visible then
    Inc(NewHeight, pnVersion.Height);
  ClientHeight := NewHeight;
end;

procedure TFormEditExternal.Save(M: TExternalCommand);
begin
  M.Filename := Trim(edFilename.Text);
  if M.IsCode then
    M.Lines := edCode.Lines.ToStringArray
  else
    M.Lines := mmArguments.Lines.ToStringArray;
  if FLanguage = elPython then
    M.Version := Trim(edVersion.Text)
  else if FLanguage = elPowerShell then
    M.Version := PowerShellVersions[cbVersion.ItemIndex];
  if mmInputs.Enabled then
    M.Inputs := TextToPairs(mmInputs.Lines, stdEditRunValue);
  M.FindMessages := cbFindMessages.Checked;
  M.Results := TextToPairs(mmResults.Lines, stdEditRunVariable);
end;

procedure TFormEditExternal.btBrowseClick(Sender: TObject);
var
  Dialog: TOpenDialog;
begin
  Dialog := TOpenDialog.Create(nil);
  try
    Dialog.Filter := Filters[FLanguage];
    Dialog.Options := [ofFileMustExist, ofHideReadOnly, ofEnableSizing];
    Dialog.FileName := Varhandler.ReplaceVarsInString(Trim(edFilename.Text));
    if Dialog.Execute(Handle) then
      edFilename.Text := Dialog.FileName;
  finally
    Dialog.Free;
  end;
end;

procedure TFormEditExternal.btOkClick(Sender: TObject);
var
  Control: TWinControl;
  Inputs: TNamePairs;
begin
  Control := edFilename;
  try
    if pnFile.Visible and (Trim(edFilename.Text) = '') then
      raise Exception.Create(stdEditExternalNoFile);
    Control := edVersion;
    if (FLanguage = elPython) and (Trim(edVersion.Text) <> '') and
      not IsPythonVersion(Trim(Varhandler.ReplaceVarsInString(
      edVersion.Text))) and not ContainsText(edVersion.Text, '%') then
      raise Exception.CreateFmt(stdErrPythonVersion, [Trim(edVersion.Text)]);
    Control := mmInputs;
    Inputs := nil;
    if mmInputs.Enabled then
      Inputs := TextToPairs(mmInputs.Lines, stdEditRunValue);
    CheckExternalNames(Inputs, nil);
    Control := mmResults;
    CheckExternalNames(nil, TextToPairs(mmResults.Lines, stdEditRunVariable));
  except
    on E: Exception do
    begin
      MessageDlg(E.Message, mtInformation, [mbOK], 0);
      ModalResult := mrNone;
      Control.SetFocus;
    end;
  end;
end;

end.
