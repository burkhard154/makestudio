(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Dialog for the command "for each"
-----------------------------------------------------------------------------*)

unit msEditForEach;

interface

uses
  System.SysUtils, System.Classes, System.UITypes, Vcl.Controls, Vcl.Forms,
  Vcl.StdCtrls, Vcl.Dialogs, msForEach;

type
  TFormEditForEach = class(TForm)
    lbVarname: TLabel;
    cbVarname: TComboBox;
    lbHint: TLabel;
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
    btOk: TButton;
    btCancel: TButton;
    procedure SourceClick(Sender: TObject);
    procedure btBrowseClick(Sender: TObject);
    procedure btOkClick(Sender: TObject);
  end;

function DlgEditForEach(M: TForEachBlock): Boolean;

implementation

{$R *.dfm}

uses
  Vcl.FileCtrl, msGlobals;

resourcestring
  stdForEachNoName = 'Enter the name of the variable for the current entry.';
  stdForEachNoVariable = 'Select the variable which contains the entries.';
  stdForEachNoPath = 'Enter the path, for example C:\Projects\*.dpr';

function DlgEditForEach(M: TForEachBlock): Boolean;
var
  Form: TFormEditForEach;
begin
  Form := TFormEditForEach.Create(nil);
  try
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
    Form.mmList.Lines.Text := string.Join(sLineBreak, M.Entries);
    Form.cbSubfolders.Checked := M.Subfolders;
    Form.SourceClick(nil);

    Result := Form.ShowModal = mrOk;
    if not Result then
      Exit;

    M.Varname := Trim(Form.cbVarname.Text);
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
      M.Entries := SplitEntries(Form.mmList.Lines.Text);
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
  finally
    Form.Free;
  end;
end;

procedure TFormEditForEach.SourceClick(Sender: TObject);
var
  HasPath: Boolean;
begin
  HasPath := rbFiles.Checked or rbFolders.Checked;
  cbVariable.Enabled := rbVariable.Checked;
  mmList.Enabled := rbList.Checked;
  edPath.Enabled := HasPath;
  btBrowse.Enabled := HasPath;
  cbSubfolders.Enabled := HasPath;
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

begin
  if not Check(cbVarname, cbVarname.Text, stdForEachNoName) then
    Exit;
  if rbVariable.Checked then
    Check(cbVariable, cbVariable.Text, stdForEachNoVariable)
  else if not rbList.Checked then
    Check(edPath, edPath.Text, stdForEachNoPath);
end;

end.
