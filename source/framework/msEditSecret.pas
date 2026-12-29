(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Dialog for the command "secret"
-----------------------------------------------------------------------------*)

unit msEditSecret;

interface

uses
  System.SysUtils, System.Classes, System.UITypes, Vcl.Controls, Vcl.Forms,
  Vcl.StdCtrls, Vcl.Dialogs, msInputs, msLanguage;

type
  TFormEditSecret = class(TLocalizedForm)
    lbVarname: TLabel;
    edVarname: TEdit;
    lbHint: TLabel;
    lbSecretName: TLabel;
    edSecretName: TEdit;
    lbSecretHint: TLabel;
    lbUser: TLabel;
    edUser: TEdit;
    lbUserHint: TLabel;
    lbDescription: TLabel;
    edDescription: TEdit;
    cbOptional: TCheckBox;
    lbStore: TLabel;
    btStore: TButton;
    btOk: TButton;
    btCancel: TButton;
    procedure btOkClick(Sender: TObject);
    procedure NameChange(Sender: TObject);
    procedure btStoreClick(Sender: TObject);
  private
    function GetDescription: TInputDescription;
  end;

function DlgEditSecret(M: TSecretCommand): Boolean;

implementation

{$R *.dfm}

uses
  msSecrets, msStoreSecret;

resourcestring
  stdEditSecretHint = 'Empty: name of the variable';
  stdEditSecretHintOptional = 'Empty: only if the caller names one';
  stdEditSecretNone = 'The password itself is not part of the program. ' +
    'Every user stores it once.';
  stdEditSecretMissing =
    'The password "%s" is not stored yet. It is not part of the program, ' +
    'every user stores it once.';
  stdEditSecretStored =
    'The password "%s" is stored for your user. It is not part of the ' +
    'program, every user stores it once.';

function DlgEditSecret(M: TSecretCommand): Boolean;
var
  Form: TFormEditSecret;
  D: TInputDescription;
begin
  Form := TFormEditSecret.Create(nil);
  try
    Form.edVarname.Text := M.Varname;
    Form.edSecretName.Text := M.SecretName;
    Form.edUser.Text := M.UserVariable;
    Form.edDescription.Text := M.Description;
    Form.cbOptional.Checked := M.Optional;
    Form.NameChange(nil);

    Result := Form.ShowModal = mrOk;
    if not Result then
      Exit;

    D := Form.GetDescription;
    M.Varname := D.Name;
    M.SecretName := D.SecretName;
    M.UserVariable := D.UserVariable;
    M.Description := D.Description;
    M.Optional := D.Optional;
  finally
    Form.Free;
  end;
end;

function TFormEditSecret.GetDescription: TInputDescription;
begin
  Result := Default (TInputDescription);
  Result.Kind := dkSecret;
  Result.Name := Trim(edVarname.Text);
  Result.SecretName := Trim(edSecretName.Text);
  Result.UserVariable := Trim(edUser.Text);
  Result.Description := Trim(edDescription.Text);
  Result.Optional := cbOptional.Checked;
end;

procedure TFormEditSecret.NameChange(Sender: TObject);
var
  Name: string;
begin
  Name := GetDescription.StoredName;
  btStore.Enabled := Name <> '';
  if cbOptional.Checked then
    lbSecretHint.Caption := stdEditSecretHintOptional
  else
    lbSecretHint.Caption := stdEditSecretHint;
  if Name = '' then
    lbStore.Caption := stdEditSecretNone
  else if IsSecretStored(Name) then
    lbStore.Caption := Format(stdEditSecretStored, [Name])
  else
    lbStore.Caption := Format(stdEditSecretMissing, [Name]);
end;

procedure TFormEditSecret.btStoreClick(Sender: TObject);
var
  Name: string;
begin
  Name := GetDescription.StoredName;
  try
    CheckSecretName(Name);
    if HasSecretEntry(Name) then
      DlgChangeSecret(Name)
    else if DlgAddSecret(Name) and
      not SameText(Name, GetDescription.StoredName) then
      edSecretName.Text := Name; // changed in the dialog
  except
    on E: Exception do
      MessageDlg(E.Message, mtInformation, [mbOK], 0);
  end;
  NameChange(nil);
end;

procedure TFormEditSecret.btOkClick(Sender: TObject);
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
