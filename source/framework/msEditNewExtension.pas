(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Dialog "New extension...": creates an extension without a DLL, see msNewExtension
-----------------------------------------------------------------------------*)

unit msEditNewExtension;

interface

uses
  System.SysUtils, System.Classes, System.UITypes, Vcl.Controls, Vcl.Forms,
  Vcl.StdCtrls, Vcl.Dialogs, msLanguage;

type
  TFormNewExtension = class(TLocalizedForm)
    lbInfo: TLabel;
    lbName: TLabel;
    edName: TEdit;
    lbFolder: TLabel;
    edFolder: TEdit;
    btBrowse: TButton;
    lbFolderHint: TLabel;
    lbLanguage: TLabel;
    cbLanguage: TComboBox;
    btOk: TButton;
    btCancel: TButton;
    procedure FormCreate(Sender: TObject);
    procedure btBrowseClick(Sender: TObject);
    procedure btOkClick(Sender: TObject);
    procedure edFolderChange(Sender: TObject);
  private
    FCreated: string;
  end;

// Returns the folder of the new extension, empty if nothing was created
function DlgNewExtension: string;

implementation

{$R *.dfm}

uses
  System.StrUtils, msExtensions, msNewExtension;

resourcestring
  stdNewExtensionInstalled = 'Every program can use extensions in this folder.';
  stdNewExtensionProject = 'For extensions of a project. A program which uses it ' +
    'needs the command "use" with this folder.';

const
  Languages: array [0 .. 1] of string = ('PowerShell', 'Python');

function DlgNewExtension: string;
var
  Form: TFormNewExtension;
begin
  Form := TFormNewExtension.Create(nil);
  try
    Form.ShowModal;
    Result := Form.FCreated;
  finally
    Form.Free;
  end;
end;

procedure TFormNewExtension.FormCreate(Sender: TObject);
begin
  cbLanguage.Items.AddStrings(Languages);
  cbLanguage.ItemIndex := 0;
  edFolder.Text := UserExtensionsFolder;
end;

procedure TFormNewExtension.edFolderChange(Sender: TObject);
begin
  lbFolderHint.Caption := IfThen(SameText(ExcludeTrailingPathDelimiter(
    Trim(edFolder.Text)), UserExtensionsFolder), stdNewExtensionInstalled,
    stdNewExtensionProject);
end;

procedure TFormNewExtension.btBrowseClick(Sender: TObject);
var
  Dialog: TFileOpenDialog;
begin
  Dialog := TFileOpenDialog.Create(nil);
  try
    Dialog.Options := [fdoPickFolders, fdoForceFileSystem];
    if DirectoryExists(edFolder.Text) then
      Dialog.DefaultFolder := edFolder.Text;
    if Dialog.Execute(Handle) then
      edFolder.Text := Dialog.FileName;
  finally
    Dialog.Free;
  end;
end;

procedure TFormNewExtension.btOkClick(Sender: TObject);
begin
  try
    // CreateExtension checks the name, but only the last part of the path
    CheckExtensionName(Trim(edName.Text));
    FCreated := CreateExtension(IncludeTrailingPathDelimiter(Trim(edFolder.Text)) +
      Trim(edName.Text), cbLanguage.ItemIndex = 1);
    ReloadInstalledExtensions;
  except
    on E: Exception do
    begin
      ModalResult := mrNone;
      MessageDlg(E.Message, mtError, [mbOK], 0);
      edName.SetFocus;
    end;
  end;
end;

end.
