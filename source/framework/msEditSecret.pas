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
  Vcl.StdCtrls, Vcl.Dialogs, msInputs;

type
  TFormEditSecret = class(TForm)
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
    lbStore: TLabel;
    btOk: TButton;
    btCancel: TButton;
    procedure btOkClick(Sender: TObject);
    procedure NameChange(Sender: TObject);
  private
    function GetDescription: TInputDescription;
  end;

function DlgEditSecret(M: TSecretCommand): Boolean;

implementation

{$R *.dfm}

resourcestring
  stdEditSecretStore =
    'The password itself is not part of the program. Store it once for ' +
    'every user in the command prompt:'#13#10#13#10'ms /secret set %s';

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
    Form.NameChange(nil);

    Result := Form.ShowModal = mrOk;
    if not Result then
      Exit;

    D := Form.GetDescription;
    M.Varname := D.Name;
    M.SecretName := D.SecretName;
    M.UserVariable := D.UserVariable;
    M.Description := D.Description;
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
end;

procedure TFormEditSecret.NameChange(Sender: TObject);
var
  Name: string;
begin
  Name := GetDescription.StoredName;
  if Name = '' then
    Name := '<name>'
  else if Name.Contains(' ') then
    Name := '"' + Name + '"';
  lbStore.Caption := Format(stdEditSecretStore, [Name]);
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
