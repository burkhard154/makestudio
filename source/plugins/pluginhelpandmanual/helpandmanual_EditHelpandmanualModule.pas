(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Dialog of the command.
-----------------------------------------------------------------------------*)

unit helpandmanual_EditHelpandmanualModule;

interface

uses
  System.SysUtils, System.Classes, Vcl.Controls, Vcl.Forms, Vcl.StdCtrls,
  msLanguage, helpandmanual_Module;

type
  TFormHelpandmanualModuleEdit = class(TLocalizedForm)
    lbProject: TLabel;
    edProject: TEdit;
    btProject: TButton;
    lbFormat: TLabel;
    cbFormat: TComboBox;
    lbOutput: TLabel;
    edOutput: TEdit;
    btOutput: TButton;
    lbOutputHint: TLabel;
    lbOptions: TLabel;
    edOptions: TEdit;
    lbOptionsHint: TLabel;
    lbProgram: TLabel;
    edProgram: TEdit;
    btProgram: TButton;
    lbProgramHint: TLabel;
    btOk: TButton;
    btCancel: TButton;
    procedure btProjectClick(Sender: TObject);
    procedure cbFormatChange(Sender: TObject);
    procedure btOutputClick(Sender: TObject);
    procedure btProgramClick(Sender: TObject);
  end;

function EditHelpandmanual(ACommand: THelpandmanualCommand): Boolean;

implementation

uses
  msPluginTool, helpandmanual_Vars;

{$R *.dfm}

resourcestring
  stdFilterProject = 'Help & Manual projects|*.hmxz;*.hmxp;*.hm4;*.hm3';
  stdFilterProgram = 'Help & Manual|helpman.exe';
  stdFilterOutput = 'Output files|*%s';

function EditHelpandmanual(ACommand: THelpandmanualCommand): Boolean;
var
  Format: THelpFormat;
  OldProgram: string;
begin
  with TFormHelpandmanualModuleEdit.Create(nil) do
    try
      for Format := Low(THelpFormat) to High(THelpFormat) do
        cbFormat.Items.Add(HelpFormatNames[Format]);
      edProject.Text := ACommand.Values[stdcProjectPath];
      edOutput.Text := ACommand.Values[stdcOutputFile];
      edOptions.Text := ACommand.Values[stdcOptions];
      cbFormat.ItemIndex := StrToIntDef(ACommand.Values[stdcOutputOpt], -1);
      OldProgram := GetHelpProgram('');
      edProgram.Text := OldProgram;
      Result := ShowModal = mrOk;
      if not Result then
        Exit;
      ACommand.Values[stdcProjectPath] := edProject.Text;
      ACommand.Values[stdcOutputFile] := edOutput.Text;
      ACommand.Values[stdcOptions] := edOptions.Text;
      // a variable instead of a format stays
      if cbFormat.ItemIndex >= 0 then
        ACommand.Values[stdcOutputOpt] := IntToStr(cbFormat.ItemIndex);
      // is valid for this computer, not for the script
      if edProgram.Text <> OldProgram then
        SaveProgramPath(stdcPluginKey, stdcCompilerPath, edProgram.Text);
    finally
      Free;
    end;
end;

procedure TFormHelpandmanualModuleEdit.btProjectClick(Sender: TObject);
begin
  BrowseFile(edProject, stdFilterProject);
end;

procedure TFormHelpandmanualModuleEdit.btOutputClick(Sender: TObject);
var
  Extension: string;
begin
  Extension := '.*';
  if cbFormat.ItemIndex >= 0 then
    Extension := HelpExtensions[THelpFormat(cbFormat.ItemIndex)];
  if edOutput.Text = '' then
    edOutput.Text := ChangeFileExt(edProject.Text, Extension);
  BrowseFile(edOutput, Format(stdFilterOutput, [Extension]), True);
end;

procedure TFormHelpandmanualModuleEdit.btProgramClick(Sender: TObject);
begin
  BrowseFile(edProgram, stdFilterProgram);
end;

procedure TFormHelpandmanualModuleEdit.cbFormatChange(Sender: TObject);
begin
  if ExtractFileExt(edOutput.Text) <> '' then
    edOutput.Text := ChangeFileExt(edOutput.Text,
      HelpExtensions[THelpFormat(cbFormat.ItemIndex)]);
end;

end.
