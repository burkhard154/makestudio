(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Dialog: what happens after an error of a scheduled script
-----------------------------------------------------------------------------*)

unit msEditErrorScript;

interface

uses
  System.SysUtils, System.Classes, System.UITypes, Vcl.Controls, Vcl.Forms,
  Vcl.StdCtrls, Vcl.ComCtrls, Vcl.Dialogs, msScheduleControls, msLanguage;

type
  TFormEditErrorScript = class(TLocalizedForm)
    rbWindows: TRadioButton;
    rbScript: TRadioButton;
    edFilename: TEdit;
    btBrowse: TButton;
    btOpen: TButton;
    lbInputs: TLabel;
    lvInputs: TListView;
    btInputs: TButton;
    cbRepeat: TCheckBox;
    edRepeat: TEdit;
    cbRepeatUnit: TComboBox;
    cbApproved: TCheckBox;
    lbInfo: TLabel;
    btOk: TButton;
    btCancel: TButton;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure edFilenameChange(Sender: TObject);
    procedure btBrowseClick(Sender: TObject);
    procedure btOpenClick(Sender: TObject);
    procedure ControlClick(Sender: TObject);
    procedure btOkClick(Sender: TObject);
  private
    FInputs: TScheduleInputs;
    function GetFilename: string;
    function Save: Boolean;
    procedure UpdateControls;
  end;

// Saves the setting for all schedules without a script of their own
function DlgEditErrorScript: Boolean;

implementation

{$R *.dfm}

uses
  msSchedule, msScheduleMessage;

resourcestring
  stdErrorScriptNoFile = 'Enter the name of the script.';

function DlgEditErrorScript: Boolean;
var
  Form: TFormEditErrorScript;
begin
  Form := TFormEditErrorScript.Create(nil);
  try
    Result := Form.ShowModal = mrOk;
  finally
    Form.Free;
  end;
end;

procedure TFormEditErrorScript.FormCreate(Sender: TObject);
var
  Script: TErrorScript;
begin
  FInputs := TScheduleInputs.Create(lvInputs, btInputs, MessageInputs);
  Script := LoadErrorScript;
  rbScript.Checked := Script.Filename <> '';
  rbWindows.Checked := not rbScript.Checked;
  FInputs.Values := Script.Inputs;
  edFilename.Text := Script.Filename;
  cbRepeat.Checked := Script.RepeatEvery > 0;
  SetDuration(edRepeat, cbRepeatUnit, 24 * 60);
  if cbRepeat.Checked then
    SetDuration(edRepeat, cbRepeatUnit, Script.RepeatEvery);
  cbApproved.Checked := Script.Approved <> '';
  UpdateControls;
end;

procedure TFormEditErrorScript.FormDestroy(Sender: TObject);
begin
  FInputs.Free;
end;

function TFormEditErrorScript.GetFilename: string;
begin
  Result := Trim(edFilename.Text);
  if Result <> '' then
    Result := ExpandFileName(Result);
end;

function TFormEditErrorScript.Save: Boolean;
var
  Script: TErrorScript;
begin
  Script := Default (TErrorScript);
  if rbScript.Checked then
  begin
    Script.Filename := GetFilename;
    if Script.Filename = '' then
      raise EScheduleError.Create(stdErrorScriptNoFile);
    Script.Inputs := FInputs.Values;
    if cbRepeat.Checked then
    begin
      Script.RepeatEvery := GetDuration(edRepeat, cbRepeatUnit);
      if Script.RepeatEvery = 0 then
        Script.RepeatEvery := -1; // is refused
    end;
    if not AskScriptSecrets(Script.Filename) then
      Exit(False);
  end;
  SetErrorScript(Script, ExtractFileDir(Script.Filename), cbApproved.Checked);
  Result := True;
end;

procedure TFormEditErrorScript.btOkClick(Sender: TObject);
begin
  try
    if not Save then
      ModalResult := mrNone;
  except
    on E: Exception do
    begin
      ModalResult := mrNone;
      MessageDlg(E.Message, mtInformation, [mbOK], 0);
    end;
  end;
end;

procedure TFormEditErrorScript.UpdateControls;
begin
  edFilename.Enabled := rbScript.Checked;
  btBrowse.Enabled := rbScript.Checked;
  btOpen.Enabled := rbScript.Checked;
  lbInputs.Enabled := rbScript.Checked;
  lvInputs.Enabled := rbScript.Checked;
  if rbScript.Checked then
    FInputs.Filename := GetFilename
  else
    FInputs.Filename := ''; // also switches the button off
  cbRepeat.Enabled := rbScript.Checked;
  edRepeat.Enabled := rbScript.Checked and cbRepeat.Checked;
  cbRepeatUnit.Enabled := edRepeat.Enabled;
  cbApproved.Enabled := rbScript.Checked;
end;

procedure TFormEditErrorScript.ControlClick(Sender: TObject);
begin
  UpdateControls;
end;

procedure TFormEditErrorScript.edFilenameChange(Sender: TObject);
begin
  UpdateControls;
end;

procedure TFormEditErrorScript.btBrowseClick(Sender: TObject);
begin
  SelectScript(edFilename);
end;

procedure TFormEditErrorScript.btOpenClick(Sender: TObject);
begin
  OpenScript(GetFilename);
end;

end.
