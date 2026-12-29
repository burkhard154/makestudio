(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Dialog of the command.
-----------------------------------------------------------------------------*)

unit wise_EditWiseModule;

interface

uses
  System.SysUtils, System.Classes, Vcl.Controls, Vcl.Forms, Vcl.StdCtrls,
  msLanguage, wise_Module;

type
  TFormWiseModuleEdit = class(TLocalizedForm)
    lbProjects: TLabel;
    lbxProjects: TListBox;
    btAdd: TButton;
    btRemove: TButton;
    lbFolder: TLabel;
    edFolder: TEdit;
    btFolder: TButton;
    lbFolderHint: TLabel;
    lbOptions: TLabel;
    edOptions: TEdit;
    lbOptionsHint: TLabel;
    lbProgram: TLabel;
    edProgram: TEdit;
    btProgram: TButton;
    lbProgramHint: TLabel;
    btOk: TButton;
    btCancel: TButton;
    procedure btAddClick(Sender: TObject);
    procedure btRemoveClick(Sender: TObject);
    procedure btFolderClick(Sender: TObject);
    procedure btProgramClick(Sender: TObject);
  end;

function EditWise(ACommand: TWiseCommand): Boolean;

implementation

uses
  Vcl.Dialogs, msPluginTool, wise_Vars;

{$R *.dfm}

resourcestring
  stdFilterProject = 'Wise projects|*.wse;*.wsi';
  stdFilterProgram = 'Wise|wise32.exe';

function EditWise(ACommand: TWiseCommand): Boolean;
begin
  with TFormWiseModuleEdit.Create(nil) do
    try
      lbxProjects.Items.Assign(ACommand.Projects);
      edFolder.Text := ACommand.Values[stdcOutputDir];
      edOptions.Text := ACommand.Values[stdcOptions];
      edProgram.Text := ACommand.Values[stdcExecPath];
      Result := ShowModal = mrOk;
      if not Result then
        Exit;
      ACommand.Projects.Assign(lbxProjects.Items);
      ACommand.Values[stdcOutputDir] := edFolder.Text;
      ACommand.Values[stdcOptions] := edOptions.Text;
      ACommand.Values[stdcExecPath] := edProgram.Text;
    finally
      Free;
    end;
end;

procedure TFormWiseModuleEdit.btAddClick(Sender: TObject);
var
  Dialog: TOpenDialog;
begin
  Dialog := TOpenDialog.Create(nil);
  try
    Dialog.Filter := stdFilterProject;
    Dialog.Options := Dialog.Options + [ofAllowMultiSelect, ofFileMustExist];
    if lbxProjects.Items.Count > 0 then
      Dialog.InitialDir := ExtractFilePath
        (lbxProjects.Items[lbxProjects.Items.Count - 1]);
    if Dialog.Execute(Handle) then
      lbxProjects.Items.AddStrings(Dialog.Files);
  finally
    Dialog.Free;
  end;
end;

procedure TFormWiseModuleEdit.btRemoveClick(Sender: TObject);
begin
  if lbxProjects.ItemIndex >= 0 then
    lbxProjects.Items.Delete(lbxProjects.ItemIndex);
end;

procedure TFormWiseModuleEdit.btFolderClick(Sender: TObject);
begin
  BrowseFolder(edFolder);
end;

procedure TFormWiseModuleEdit.btProgramClick(Sender: TObject);
begin
  BrowseFile(edProgram, stdFilterProgram);
end;

end.
