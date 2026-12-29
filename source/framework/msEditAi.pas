(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Dialog for the commands "ai.ask" and "ai.extract"
-----------------------------------------------------------------------------*)

unit msEditAi;

interface

uses
  System.SysUtils, System.Classes, System.UITypes, Vcl.Controls, Vcl.Forms,
  Vcl.StdCtrls, Vcl.ExtCtrls, Vcl.Dialogs, msAiCommands, msLanguage;

type
  TFormEditAi = class(TLocalizedForm)
    pnTask: TPanel;
    lbTask: TLabel;
    mmTask: TMemo;
    pnData: TPanel;
    rbNone: TRadioButton;
    rbText: TRadioButton;
    rbFile: TRadioButton;
    mmText: TMemo;
    edFilename: TEdit;
    btBrowse: TButton;
    pnFields: TPanel;
    lbFields: TLabel;
    mmFields: TMemo;
    cbList: TCheckBox;
    pnSaveAs: TPanel;
    lbSaveAs: TLabel;
    edSaveAs: TEdit;
    btSaveAs: TButton;
    pnOptions: TPanel;
    lbService: TLabel;
    cbService: TComboBox;
    lbModel: TLabel;
    edModel: TEdit;
    lbMaxSize: TLabel;
    edMaxSize: TEdit;
    lbTimeout: TLabel;
    edTimeout: TEdit;
    lbResults: TLabel;
    mmResults: TMemo;
    lbInfo: TLabel;
    btOk: TButton;
    btCancel: TButton;
    procedure DataClick(Sender: TObject);
    procedure btBrowseClick(Sender: TObject);
    procedure btSaveAsClick(Sender: TObject);
    procedure btOkClick(Sender: TObject);
  private
    procedure Init(M: TAiCommand);
    procedure Save(M: TAiCommand);
  end;

function DlgEditAi(M: TAiCommand): Boolean;

implementation

{$R *.dfm}

uses
  msGlobals, msRun, msEditRun, msAiServices, msAiFields;

resourcestring
  stdEditAiNoText = 'Enter the text, or choose "Only the task".';
  stdEditAiFilter = 'Texts, PDF, pictures|*.txt;*.log;*.csv;*.md;*.json;' +
    '*.xml;*.pdf;*.jpg;*.jpeg;*.png;*.gif;*.webp';
  stdEditAiNoFile = 'Enter the name of the file.';

function DlgEditAi(M: TAiCommand): Boolean;
var
  Form: TFormEditAi;
begin
  Form := TFormEditAi.Create(nil);
  try
    Form.Init(M);
    Result := Form.ShowModal = mrOk;
    if Result then
      Form.Save(M);
  finally
    Form.Free;
  end;
end;

procedure TFormEditAi.Init(M: TAiCommand);
var
  S: TAiService;
begin
  if M.IsExtract then
    Caption := stdAIEXTRACTCaption
  else
    Caption := stdAIASKCaption;
  pnFields.Visible := M.IsExtract;
  pnSaveAs.Visible := not M.IsExtract;
  if M.IsExtract then
    ClientHeight := ClientHeight - pnSaveAs.Height
  else
    ClientHeight := ClientHeight - pnFields.Height;

  mmTask.Lines.Clear;
  mmTask.Lines.AddStrings(M.Task);
  mmText.Lines.Clear;
  mmText.Lines.AddStrings(M.Text);
  edFilename.Text := M.Filename;
  if M.Filename <> '' then
    rbFile.Checked := True
  else if M.Text <> nil then
    rbText.Checked := True
  else
    rbNone.Checked := True;
  mmFields.Lines.Clear;
  mmFields.Lines.AddStrings(M.Fields);
  cbList.Checked := M.IsList;
  edSaveAs.Text := M.SaveAs;
  try
    for S in LoadAiSettings.Services do
      cbService.Items.Add(S.Name);
  except
    on EAiError do
      ; // is reported at the start, here it is only a suggestion
  end;
  cbService.Text := M.Service;
  edModel.Text := M.Model;
  edMaxSize.Text := M.MaxSize;
  edTimeout.Text := M.Timeout;
  mmResults.Lines.Text := PairsToText(M.Results);
  DataClick(nil);
end;

procedure TFormEditAi.Save(M: TAiCommand);
begin
  M.Task := mmTask.Lines.ToStringArray;
  M.Text := nil;
  M.Filename := '';
  if rbText.Checked then
    M.Text := mmText.Lines.ToStringArray
  else if rbFile.Checked then
    M.Filename := Trim(edFilename.Text);
  if M.IsExtract then
  begin
    M.Fields := mmFields.Lines.ToStringArray;
    M.IsList := cbList.Checked;
  end
  else
    M.SaveAs := Trim(edSaveAs.Text);
  M.Service := Trim(cbService.Text);
  M.Model := Trim(edModel.Text);
  M.MaxSize := Trim(edMaxSize.Text);
  M.Timeout := Trim(edTimeout.Text);
  M.Results := TextToPairs(mmResults.Lines, stdEditRunVariable);
end;

procedure TFormEditAi.DataClick(Sender: TObject);
begin
  mmText.Enabled := rbText.Checked;
  edFilename.Enabled := rbFile.Checked;
  btBrowse.Enabled := rbFile.Checked;
end;

procedure TFormEditAi.btBrowseClick(Sender: TObject);
var
  Dialog: TOpenDialog;
begin
  Dialog := TOpenDialog.Create(nil);
  try
    Dialog.Filter := stdEditAiFilter + '|*.*|*.*';
    Dialog.Options := [ofFileMustExist, ofHideReadOnly, ofEnableSizing];
    Dialog.FileName := Varhandler.ReplaceVarsInString(Trim(edFilename.Text));
    if Dialog.Execute(Handle) then
      edFilename.Text := Dialog.FileName;
  finally
    Dialog.Free;
  end;
end;

procedure TFormEditAi.btSaveAsClick(Sender: TObject);
var
  Dialog: TSaveDialog;
begin
  Dialog := TSaveDialog.Create(nil);
  try
    Dialog.Filter := '*.*|*.*';
    // it is written again at every run
    Dialog.Options := [ofHideReadOnly, ofEnableSizing, ofPathMustExist];
    Dialog.FileName := Varhandler.ReplaceVarsInString(Trim(edSaveAs.Text));
    if Dialog.Execute(Handle) then
      edSaveAs.Text := Dialog.FileName;
  finally
    Dialog.Free;
  end;
end;

procedure TFormEditAi.btOkClick(Sender: TObject);

  procedure CheckNumber(const AName, AValue: string; AMax: Integer);
  var
    N: Integer;
  begin
    if not AValue.Contains('%') and (not TryStrToInt(Trim(AValue), N) or
      (N < 1) or (N > AMax)) then
      raise EAiError.CreateFmt(stdErrAiNumber, [AName, AMax]);
  end;

var
  Control: TWinControl;
begin
  Control := mmTask;
  try
    if Trim(mmTask.Text) = '' then
      raise EAiError.Create(stdErrAiTask);
    Control := mmText;
    if rbText.Checked and (Trim(mmText.Text) = '') then
      raise EAiError.Create(stdEditAiNoText);
    Control := edFilename;
    if rbFile.Checked and (Trim(edFilename.Text) = '') then
      raise EAiError.Create(stdEditAiNoFile);
    Control := mmFields;
    if pnFields.Visible and not string(mmFields.Text).Contains('%') then
      ParseAiFields(mmFields.Lines.ToStringArray);
    Control := edMaxSize;
    CheckNumber('max-size', edMaxSize.Text, MaxInt);
    Control := edTimeout;
    CheckNumber('timeout', edTimeout.Text, MaxAiTimeout);
    Control := mmResults;
    CheckAiResults(TextToPairs(mmResults.Lines, stdEditRunVariable));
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
