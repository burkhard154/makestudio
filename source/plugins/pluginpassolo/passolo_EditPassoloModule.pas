(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Dialog of the command.
-----------------------------------------------------------------------------*)

unit passolo_EditPassoloModule;

interface

uses
  System.SysUtils, System.Classes, Vcl.Controls, Vcl.Forms, Vcl.StdCtrls,
  msLanguage, passolo_Module;

type
  TFormPassoloModuleEdit = class(TLocalizedForm)
    lbProject: TLabel;
    edProject: TEdit;
    btProject: TButton;
    lbCommands: TLabel;
    edCommands: TEdit;
    lbCommandsHint: TLabel;
    lbProgram: TLabel;
    edProgram: TEdit;
    btProgram: TButton;
    lbProgramHint: TLabel;
    btOk: TButton;
    btCancel: TButton;
    procedure btProjectClick(Sender: TObject);
    procedure btProgramClick(Sender: TObject);
  end;

function EditPassolo(ACommand: TPassoloCommand): Boolean;

implementation

uses
  msPluginTool, passolo_Vars;

{$R *.dfm}

resourcestring
  stdFilterProject = 'Passolo projects|*.lpu';
  stdFilterProgram = 'Passolo|psl.exe;pslcmd.exe';

function EditPassolo(ACommand: TPassoloCommand): Boolean;
var
  OldProgram: string;
begin
  with TFormPassoloModuleEdit.Create(nil) do
    try
      edProject.Text := ACommand.Values[stdcProjectPath];
      edCommands.Text := ACommand.Values[stdcCommands];
      OldProgram := GetPassoloProgram;
      edProgram.Text := OldProgram;
      Result := ShowModal = mrOk;
      if not Result then
        Exit;
      ACommand.Values[stdcProjectPath] := edProject.Text;
      ACommand.Values[stdcCommands] := edCommands.Text;
      // is valid for this computer, not for the script
      if edProgram.Text <> OldProgram then
        SaveProgramPath(stdcPluginKey, stdcProgramPath, edProgram.Text);
    finally
      Free;
    end;
end;

procedure TFormPassoloModuleEdit.btProjectClick(Sender: TObject);
begin
  BrowseFile(edProject, stdFilterProject);
end;

procedure TFormPassoloModuleEdit.btProgramClick(Sender: TObject);
begin
  BrowseFile(edProgram, stdFilterProgram);
end;

end.
