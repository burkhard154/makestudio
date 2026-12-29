(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Dialog "New plugin...": creates a plugin without a DLL, see msNewPlugin
-----------------------------------------------------------------------------*)

unit msEditNewPlugin;

interface

uses
  System.SysUtils, System.Classes, System.UITypes, Vcl.Controls, Vcl.Forms,
  Vcl.StdCtrls, Vcl.Dialogs, msLanguage;

type
  TFormNewPlugin = class(TLocalizedForm)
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

// Returns the folder of the new plugin, empty if nothing was created
function DlgNewPlugin: string;

implementation

{$R *.dfm}

uses
  System.StrUtils, msPluginFolders, msNewPlugin;

resourcestring
  stdNewPluginInstalled = 'Every program can use plugins in this folder.';
  stdNewPluginProject = 'For plugins of a project. A program which uses it ' +
    'needs the command "use" with this folder.';

const
  Languages: array [0 .. 1] of string = ('PowerShell', 'Python');

function DlgNewPlugin: string;
var
  Form: TFormNewPlugin;
begin
  Form := TFormNewPlugin.Create(nil);
  try
    Form.ShowModal;
    Result := Form.FCreated;
  finally
    Form.Free;
  end;
end;

procedure TFormNewPlugin.FormCreate(Sender: TObject);
begin
  cbLanguage.Items.AddStrings(Languages);
  cbLanguage.ItemIndex := 0;
  edFolder.Text := UserPluginsFolder;
end;

procedure TFormNewPlugin.edFolderChange(Sender: TObject);
begin
  lbFolderHint.Caption := IfThen(SameText(ExcludeTrailingPathDelimiter(
    Trim(edFolder.Text)), UserPluginsFolder), stdNewPluginInstalled,
    stdNewPluginProject);
end;

procedure TFormNewPlugin.btBrowseClick(Sender: TObject);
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

procedure TFormNewPlugin.btOkClick(Sender: TObject);
begin
  try
    // CreatePlugin checks the name, but only the last part of the path
    CheckPluginName(Trim(edName.Text));
    FCreated := CreatePlugin(IncludeTrailingPathDelimiter(Trim(edFolder.Text)) +
      Trim(edName.Text), cbLanguage.ItemIndex = 1);
    ReloadInstalledPlugins;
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
