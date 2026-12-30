(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Dialog for the commands "description" and "use"
-----------------------------------------------------------------------------*)

unit msEditHead;

interface

uses
  System.SysUtils, System.Classes, System.UITypes, Vcl.Controls, Vcl.Forms,
  Vcl.StdCtrls, Vcl.Dialogs, msInputs, msLanguage;

type
  TFormEditHead = class(TLocalizedForm)
    lbValue: TLabel;
    edValue: TEdit;
    btBrowse: TButton;
    lbHint: TLabel;
    btOk: TButton;
    btCancel: TButton;
    procedure btBrowseClick(Sender: TObject);
    procedure btOkClick(Sender: TObject);
  private
    FIsUse: Boolean;
  end;

function DlgEditHead(M: THeadCommand): Boolean;

implementation

{$R *.dfm}

uses
  msGlobals, msExtensions, msScriptFormat;

resourcestring
  stdEditHeadText = 'What does this program do?';
  stdEditHeadTextHint = 'If the program is a command of an extension, the text is ' +
    'shown in its dialog.';
  stdEditHeadFolder = 'Folder of the extension';
  stdEditHeadFolderHint = 'The scripts in this folder can be used as ' +
    'commands. Relative paths start at the folder of the program. Variables ' +
    'are not possible.';
  stdEditHeadSelect = 'Select folder';

function DlgEditHead(M: THeadCommand): Boolean;
var
  Form: TFormEditHead;
begin
  Form := TFormEditHead.Create(nil);
  try
    Form.FIsUse := M is TUseCommand;
    if Form.FIsUse then
    begin
      Form.Caption := stdUSECaption;
      Form.lbValue.Caption := stdEditHeadFolder;
      Form.lbHint.Caption := stdEditHeadFolderHint;
    end
    else
    begin
      Form.Caption := stdDESCRIPTIONCaption;
      Form.lbValue.Caption := stdEditHeadText;
      Form.lbHint.Caption := stdEditHeadTextHint;
      Form.btBrowse.Visible := False;
      Form.edValue.Width := Form.btBrowse.BoundsRect.Right - Form.edValue.Left;
    end;
    Form.edValue.Text := M.Value;
    Result := Form.ShowModal = mrOk;
    if Result then
      M.Value := Form.edValue.Text;
  finally
    Form.Free;
  end;
end;

procedure TFormEditHead.btBrowseClick(Sender: TObject);
var
  Dialog: TFileOpenDialog;
begin
  Dialog := TFileOpenDialog.Create(nil);
  try
    Dialog.Title := stdEditHeadSelect;
    Dialog.Options := [fdoPickFolders, fdoForceFileSystem];
    if DirectoryExists(edValue.Text) then
      Dialog.DefaultFolder := edValue.Text
    else
      Dialog.DefaultFolder := ExtractFileDir(Programhandler.Filename);
    if Dialog.Execute(Handle) then
      edValue.Text := Dialog.FileName;
  finally
    Dialog.Free;
  end;
end;

procedure TFormEditHead.btOkClick(Sender: TObject);
begin
  edValue.Text := Trim(edValue.Text);
  if not FIsUse then
    Exit;
  try
    // relative to the program, like in the text of a script
    if Programhandler.Filename <> '' then
      edValue.Text := ResolvePath(edValue.Text,
        ExtractFileDir(Programhandler.Filename));
    if IsRelativePath(edValue.Text) then
      raise Exception.CreateFmt(stdErrExtensionFolder, [edValue.Text]);
    LoadExtensionFolder(edValue.Text);
  except
    on E: Exception do
    begin
      ModalResult := mrNone;
      MessageDlg(E.Message, mtInformation, [mbOK], 0);
      edValue.SetFocus;
    end;
  end;
end;

end.
