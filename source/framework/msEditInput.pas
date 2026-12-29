(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Dialog for the commands "input" and "result"
-----------------------------------------------------------------------------*)

unit msEditInput;

interface

uses
  System.SysUtils, System.Classes, System.UITypes, Vcl.Controls, Vcl.Forms,
  Vcl.StdCtrls, Vcl.Dialogs, msInputs, msLanguage;

type
  TFormEditInput = class(TLocalizedForm)
    lbVarname: TLabel;
    edVarname: TEdit;
    lbHint: TLabel;
    lbDescription: TLabel;
    edDescription: TEdit;
    lbType: TLabel;
    cbType: TComboBox;
    cbDefault: TCheckBox;
    edDefault: TEdit;
    lbValues: TLabel;
    mmValues: TMemo;
    btOk: TButton;
    btCancel: TButton;
    procedure SettingClick(Sender: TObject);
    procedure btOkClick(Sender: TObject);
  private
    FIsInput: Boolean;
    FDefault: string;
    function GetDescription: TInputDescription;
  end;

function DlgEditInput(M: TResultCommand): Boolean;

implementation

{$R *.dfm}

uses
  System.StrUtils, msForEach;

resourcestring
  stdEditResultTitle = 'Result';
  stdEditResultHint = 'The program must set this variable';

function DlgEditInput(M: TResultCommand): Boolean;
var
  Form: TFormEditInput;
  Input: TInputCommand;
  D: TInputDescription;
begin
  Input := nil;
  if M is TInputCommand then
    Input := TInputCommand(M);
  Form := TFormEditInput.Create(nil);
  try
    Form.FIsInput := Input <> nil;
    Form.edVarname.Text := M.Varname;
    Form.edDescription.Text := M.Description;
    if Input <> nil then
    begin
      Form.cbType.ItemIndex := IndexStr(Input.DataType, InputTypes);
      Form.cbDefault.Checked := Input.HasDefault;
      Form.edDefault.Text := Input.Default;
      Form.FDefault := Input.Default;
      Form.mmValues.Lines.Text := EntriesToText(Input.Values);
    end
    else
    begin
      Form.Caption := stdEditResultTitle;
      Form.lbHint.Caption := stdEditResultHint;
      Form.lbType.Visible := False;
      Form.cbType.Visible := False;
      Form.cbDefault.Visible := False;
      Form.edDefault.Visible := False;
      Form.lbValues.Visible := False;
      Form.mmValues.Visible := False;
      Form.ClientHeight := Form.ClientHeight - (Form.btOk.Top -
        Form.lbType.Top);
      Form.btOk.Top := Form.lbType.Top;
      Form.btCancel.Top := Form.lbType.Top;
    end;
    Form.SettingClick(nil);

    Result := Form.ShowModal = mrOk;
    if not Result then
      Exit;

    D := Form.GetDescription;
    M.Varname := D.Name;
    M.Description := D.Description;
    if Input <> nil then
    begin
      Input.DataType := D.DataType;
      Input.HasDefault := D.HasDefault;
      Input.Default := D.Default;
      Input.Values := D.Values;
    end;
  finally
    Form.Free;
  end;
end;

function TFormEditInput.GetDescription: TInputDescription;
begin
  Result := Default (TInputDescription);
  if not FIsInput then
    Result.Kind := dkResult;
  Result.Name := Trim(edVarname.Text);
  Result.Description := Trim(edDescription.Text);
  if not FIsInput then
    Exit;
  if cbType.ItemIndex >= 0 then
    Result.DataType := InputTypes[cbType.ItemIndex];
  Result.HasDefault := cbDefault.Checked;
  if Result.HasDefault then
    // the field cannot show several lines
    if edDefault.Modified or not FDefault.Contains(#10) then
      Result.Default := edDefault.Text
    else
      Result.Default := FDefault;
  if mmValues.Enabled then
    Result.Values := TextToEntries(mmValues.Lines.Text);
end;

procedure TFormEditInput.SettingClick(Sender: TObject);
begin
  edDefault.Enabled := cbDefault.Checked;
  // true and false need no list
  mmValues.Enabled := (cbType.ItemIndex < 0) or
    (InputTypes[cbType.ItemIndex] <> itBool);
  lbValues.Enabled := mmValues.Enabled;
end;

procedure TFormEditInput.btOkClick(Sender: TObject);
begin
  try
    CheckDescription(GetDescription);
  except
    on E: EInputError do
    begin
      MessageDlg(E.Message, mtInformation, [mbOK], 0);
      ModalResult := mrNone;
    end;
  end;
end;

end.
