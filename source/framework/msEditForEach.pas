(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Dialog for the commands "for each" and "Set list"
-----------------------------------------------------------------------------*)

unit msEditForEach;

interface

uses
  System.SysUtils, System.Classes, System.UITypes, Vcl.Controls, Vcl.Forms,
  Vcl.StdCtrls, Vcl.Dialogs, msForEach, msLanguage;

type
  TFormEditForEach = class(TLocalizedForm)
    lbVarname: TLabel;
    cbVarname: TComboBox;
    lbHint: TLabel;
    cbAppend: TCheckBox;
    rbVariable: TRadioButton;
    cbVariable: TComboBox;
    rbList: TRadioButton;
    mmList: TMemo;
    rbFiles: TRadioButton;
    rbFolders: TRadioButton;
    edPath: TEdit;
    btBrowse: TButton;
    cbSubfolders: TCheckBox;
    lbPath: TLabel;
    cbOnlyNew: TCheckBox;
    edOnlyNew: TEdit;
    btOnlyNew: TButton;
    btForget: TButton;
    lbKey: TLabel;
    edKey: TEdit;
    cbForgetMissing: TCheckBox;
    lbMinAge: TLabel;
    edMinAge: TEdit;
    cbKeepGoing: TCheckBox;
    btOk: TButton;
    btCancel: TButton;
    procedure SourceClick(Sender: TObject);
    procedure btBrowseClick(Sender: TObject);
    procedure btOkClick(Sender: TObject);
    procedure btOnlyNewClick(Sender: TObject);
    procedure btForgetClick(Sender: TObject);
  private
    FCommand: TEntriesCommand;
    procedure ShowLoop(ALoop: TForEachBlock);
    procedure SaveLoop(ALoop: TForEachBlock);
    procedure HideLoop;
    function ProcessedPath: string;
  end;

function DlgEditEntries(M: TEntriesCommand): Boolean;

implementation

{$R *.dfm}

uses
  System.StrUtils, System.Variants, Vcl.FileCtrl, msGlobals, msProgram,
  msScriptFormat;

resourcestring
  stdForEachNoName = 'Enter the name of the variable for the current entry.';
  stdForEachNoVariable = 'Select the variable which contains the entries.';
  stdSetListTitle = 'Set list';
  stdSetListVariable = 'Variable for the list';
  stdSetListCountOf = 'Number of entries of a variable';
  stdSetListEntries = 'List, one entry per line';
  stdSetListNoName = 'Enter the name of the variable for the list.';
  stdForEachNoOnlyNew = 'Enter the file in which the processed entries are ' +
    'noted, for example in.done';
  stdForEachNoAge = 'Enter a whole number of seconds, 0 for all files.';
  stdForEachForget = 'Delete "%s"? In the next run all entries are new.';
  stdForEachNothing = 'There are no processed entries, the file "%s" does ' +
    'not exist.';
  stdForEachDeleteFailed = 'The file "%s" cannot be deleted.';
  stdForEachDoneFilter = 'Processed entries (*.done)|*.done|All files (*.*)|' +
    '*.*';
  stdForEachNoPath = 'Enter the path, for example C:\Projects\*.dpr';

function DlgEditEntries(M: TEntriesCommand): Boolean;
var
  Form: TFormEditForEach;
begin
  Form := TFormEditForEach.Create(nil);
  try
    Form.FCommand := M;
    if M is TForEachBlock then
      Form.ShowLoop(TForEachBlock(M))
    else
      Form.HideLoop;
    if M is TSetListCommand then
    begin
      Form.Caption := stdSetListTitle;
      Form.lbVarname.Caption := stdSetListVariable;
      Form.rbVariable.Caption := stdSetListCountOf;
      Form.rbList.Caption := stdSetListEntries;
      Form.lbHint.Visible := False;
      Form.cbAppend.Visible := True;
      Form.cbAppend.Checked := TSetListCommand(M).Append;
    end;
    Varhandler.GetVarList(Form.cbVarname.Items);
    Form.cbVariable.Items := Form.cbVarname.Items;
    Form.cbVarname.Text := M.Varname;
    Form.rbVariable.Checked := M.Source = fsVariable;
    Form.rbList.Checked := M.Source = fsList;
    Form.rbFiles.Checked := M.Source = fsFiles;
    Form.rbFolders.Checked := M.Source = fsFolders;
    if M.Source = fsVariable then
      Form.cbVariable.Text := M.Value
    else
      Form.edPath.Text := M.Value;
    Form.mmList.Lines.Text := EntriesToText(M.Entries);
    Form.cbSubfolders.Checked := M.Subfolders;
    Form.SourceClick(nil);

    Result := Form.ShowModal = mrOk;
    if not Result then
      Exit;

    M.Varname := Trim(Form.cbVarname.Text);
    if M is TSetListCommand then
      TSetListCommand(M).Append := Form.cbAppend.Checked and
        not Form.rbVariable.Checked;
    M.Value := '';
    M.Entries := nil;
    M.Subfolders := False;
    if Form.rbVariable.Checked then
    begin
      M.Source := fsVariable;
      M.Value := Trim(Form.cbVariable.Text);
    end
    else if Form.rbList.Checked then
    begin
      M.Source := fsList;
      M.Entries := TextToEntries(Form.mmList.Lines.Text);
    end
    else
    begin
      if Form.rbFiles.Checked then
        M.Source := fsFiles
      else
        M.Source := fsFolders;
      M.Value := Trim(Form.edPath.Text);
      M.Subfolders := Form.cbSubfolders.Checked;
    end;
    if M is TForEachBlock then
      Form.SaveLoop(TForEachBlock(M));
  finally
    Form.Free;
  end;
end;

procedure TFormEditForEach.ShowLoop(ALoop: TForEachBlock);
begin
  cbOnlyNew.Checked := ALoop.OnlyNew <> '';
  edOnlyNew.Text := ALoop.OnlyNew;
  edKey.Text := ALoop.Key;
  cbForgetMissing.Checked := ALoop.ForgetMissing;
  edMinAge.Text := IntToStr(ALoop.MinAge);
  cbKeepGoing.Checked := ALoop.KeepGoing;
end;

// Options which do not fit to the entries would only cause an error
procedure TFormEditForEach.SaveLoop(ALoop: TForEachBlock);
begin
  ALoop.OnlyNew := '';
  if cbOnlyNew.Checked then
    ALoop.OnlyNew := ProcessedPath;
  ALoop.Key := '';
  if edKey.Enabled then
    ALoop.Key := Trim(edKey.Text);
  ALoop.ForgetMissing := cbForgetMissing.Enabled and cbForgetMissing.Checked;
  ALoop.MinAge := 0;
  if edMinAge.Enabled then
    ALoop.MinAge := StrToIntDef(Trim(edMinAge.Text), 0);
  ALoop.KeepGoing := cbKeepGoing.Checked;
end;

procedure TFormEditForEach.HideLoop;
var
  Space: Integer;
  C: TControl;
begin
  for C in TArray<TControl>.Create(cbOnlyNew, edOnlyNew, btOnlyNew, btForget,
    lbKey, edKey, cbForgetMissing, lbMinAge, edMinAge, cbKeepGoing) do
    C.Visible := False;
  Space := btOk.Top - cbOnlyNew.Top;
  btOk.Top := btOk.Top - Space;
  btCancel.Top := btCancel.Top - Space;
  ClientHeight := ClientHeight - Space;
end;

// Like other files of a script: a short name is next to the script
function TFormEditForEach.ProcessedPath: string;
var
  Folder: string;
begin
  Result := Trim(edOnlyNew.Text);
  Folder := VarToStr(Varhandler.GetVar(stdcActiveScriptDir));
  if (Result <> '') and IsRelativePath(Result) and (Folder <> '') then
    Result := ExpandFileName(IncludeTrailingPathDelimiter(Folder) + Result);
end;

procedure TFormEditForEach.btOnlyNewClick(Sender: TObject);
var
  Dialog: TSaveDialog;
begin
  Dialog := TSaveDialog.Create(Self);
  try
    Dialog.Filter := stdForEachDoneFilter;
    Dialog.DefaultExt := 'done';
    Dialog.FileName := FCommand.ResolveRunPath(ProcessedPath);
    if ProcessedPath = '' then
    begin
      Dialog.FileName := '';
      Dialog.InitialDir := VarToStr(Varhandler.GetVar(stdcActiveScriptDir));
    end;
    if Dialog.Execute then
      edOnlyNew.Text := Dialog.FileName;
  finally
    Dialog.Free;
  end;
end;

procedure TFormEditForEach.btForgetClick(Sender: TObject);
var
  Filename: string;
begin
  if ProcessedPath = '' then
    Exit;
  Filename := FCommand.ResolveRunPath(ProcessedPath);
  if not FileExists(Filename) then
    MessageDlg(Format(stdForEachNothing, [Filename]), mtInformation, [mbOK], 0)
  else if MessageDlg(Format(stdForEachForget, [Filename]), mtConfirmation,
    [mbYes, mbNo], 0) = mrYes then
    if not DeleteFile(Filename) then
      MessageDlg(Format(stdForEachDeleteFailed, [Filename]), mtError,
        [mbOK], 0);
end;

procedure TFormEditForEach.SourceClick(Sender: TObject);
var
  HasPath: Boolean;
begin
  HasPath := rbFiles.Checked or rbFolders.Checked;
  cbVariable.Enabled := rbVariable.Checked;
  cbAppend.Enabled := not rbVariable.Checked;
  mmList.Enabled := rbList.Checked;
  edPath.Enabled := HasPath;
  btBrowse.Enabled := HasPath;
  cbSubfolders.Enabled := HasPath;
  edOnlyNew.Enabled := cbOnlyNew.Checked;
  btOnlyNew.Enabled := cbOnlyNew.Checked;
  btForget.Enabled := cbOnlyNew.Checked;
  edKey.Enabled := cbOnlyNew.Checked and rbVariable.Checked;
  lbKey.Enabled := edKey.Enabled;
  cbForgetMissing.Enabled := cbOnlyNew.Checked;
  edMinAge.Enabled := rbFiles.Checked;
  lbMinAge.Enabled := edMinAge.Enabled;
end;

procedure TFormEditForEach.btBrowseClick(Sender: TObject);
var
  Folder, Mask: string;
begin
  Folder := ExtractFileDir(edPath.Text);
  Mask := ExtractFileName(edPath.Text);
  if Mask = '' then
    Mask := '*';
  if SelectDirectory('', '', Folder, [sdNewUI], Self) then
    edPath.Text := IncludeTrailingPathDelimiter(Folder) + Mask;
end;

procedure TFormEditForEach.btOkClick(Sender: TObject);

  function Check(AEdit: TWinControl; const AText, AMessage: string): Boolean;
  begin
    Result := Trim(AText) <> '';
    if not Result then
    begin
      MessageDlg(AMessage, mtInformation, [mbOK], 0);
      ModalResult := mrNone;
      AEdit.SetFocus;
    end;
  end;

var
  Age: Integer;
begin
  if not Check(cbVarname, cbVarname.Text, IfThen(cbAppend.Visible,
    stdSetListNoName, stdForEachNoName)) then
    Exit;
  if rbVariable.Checked then
  begin
    if not Check(cbVariable, cbVariable.Text, stdForEachNoVariable) then
      Exit;
  end
  else if not rbList.Checked and not Check(edPath, edPath.Text,
    stdForEachNoPath) then
    Exit;
  if cbOnlyNew.Checked and not Check(edOnlyNew, edOnlyNew.Text,
    stdForEachNoOnlyNew) then
    Exit;
  if (FCommand is TForEachBlock) and edMinAge.Enabled and (not TryStrToInt(Trim(edMinAge.Text), Age) or
    (Age < 0)) then
    Check(edMinAge, '', stdForEachNoAge);
end;

end.
