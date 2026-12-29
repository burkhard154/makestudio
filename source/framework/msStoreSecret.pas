(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Dialog which stores a password for the user
-----------------------------------------------------------------------------*)

unit msStoreSecret;

interface

uses
  System.SysUtils, System.Classes, System.UITypes, Vcl.Controls, Vcl.Forms,
  Vcl.StdCtrls, Vcl.ExtCtrls, Vcl.Dialogs, msInputs, msLanguage;

type
  TFormStoreSecret = class(TLocalizedForm)
    lbInfo: TLabel;
    pnFields: TPanel;
    lbName: TLabel;
    edName: TEdit;
    lbUser: TLabel;
    edUser: TEdit;
    lbUserHint: TLabel;
    lbPassword: TLabel;
    edPassword: TEdit;
    cbShow: TCheckBox;
    btOk: TButton;
    btCancel: TButton;
    procedure btOkClick(Sender: TObject);
    procedure cbShowClick(Sender: TObject);
  private
    FIsChange: Boolean;
    procedure SetInfo(const AText: string);
  end;

// The dialogs never show a stored password.
// AName can be empty. Returns the name of the new password in AName
function DlgAddSecret(var AName: string): Boolean;
function DlgChangeSecret(const AName: string): Boolean;
// A program needs the password. AProgram: file name, can be empty
function DlgMissingSecret(const ADescription: TInputDescription;
  const AProgram: string): Boolean;

implementation

{$R *.dfm}

uses
  msSecrets;

resourcestring
  stdSecretInfoAdd =
    'Programs use the password by its name. Windows stores it encrypted for ' +
    'your user on this computer.';
  stdSecretInfoChange =
    'The stored password is not shown. If you do not enter a new one, only ' +
    'the user name is changed.';
  stdSecretInfoMissing =
    'needs the password "%s", which is not stored yet. Windows stores it ' +
    'encrypted for your user, so you only enter it once.';
  stdSecretThisProgram = 'This program';
  stdSecretReplace = 'The password "%s" is already stored. Replace it?';

function DlgAddSecret(var AName: string): Boolean;
var
  Form: TFormStoreSecret;
begin
  Form := TFormStoreSecret.Create(nil);
  try
    Form.SetInfo(stdSecretInfoAdd);
    Form.edName.Text := AName;
    if AName <> '' then
      Form.ActiveControl := Form.edPassword;
    Result := Form.ShowModal = mrOk;
    if Result then
      AName := Trim(Form.edName.Text);
  finally
    Form.Free;
  end;
end;

function DlgChangeSecret(const AName: string): Boolean;
var
  Form: TFormStoreSecret;
begin
  Form := TFormStoreSecret.Create(nil);
  try
    Form.FIsChange := True;
    Form.SetInfo(stdSecretInfoChange);
    Form.edName.Text := AName;
    Form.edName.Enabled := False;
    Form.edUser.Text := GetSecretUser(AName);
    Form.ActiveControl := Form.edPassword;
    Result := Form.ShowModal = mrOk;
  finally
    Form.Free;
  end;
end;

function DlgMissingSecret(const ADescription: TInputDescription;
  const AProgram: string): Boolean;
var
  Form: TFormStoreSecret;
  S: string;
begin
  Form := TFormStoreSecret.Create(nil);
  try
    S := stdSecretThisProgram;
    if AProgram <> '' then
      S := '"' + ExtractFileName(AProgram) + '"';
    S := S + ' ' + Format(stdSecretInfoMissing, [ADescription.StoredName]);
    if ADescription.Description <> '' then
      S := S + sLineBreak + sLineBreak + ADescription.Description;
    Form.SetInfo(S);
    Form.edName.Text := ADescription.StoredName;
    Form.edName.Enabled := False;
    Form.ActiveControl := Form.edPassword;
    // the program does not use the user name
    if ADescription.UserVariable = '' then
    begin
      Form.lbUser.Enabled := False;
      Form.edUser.Enabled := False;
      Form.lbUserHint.Visible := False;
    end
    else
      Form.ActiveControl := Form.edUser;
    Result := Form.ShowModal = mrOk;
  finally
    Form.Free;
  end;
end;

{ TFormStoreSecret }

procedure TFormStoreSecret.SetInfo(const AText: string);
begin
  // an empty label with AutoSize becomes narrow
  lbInfo.Width := ClientWidth - 2 * lbInfo.Left;
  lbInfo.Caption := AText;
  pnFields.Top := lbInfo.Top + lbInfo.Height + ScaleValue(16);
  ClientHeight := pnFields.Top + pnFields.Height;
end;

procedure TFormStoreSecret.cbShowClick(Sender: TObject);
begin
  if cbShow.Checked then
    edPassword.PasswordChar := #0
  else
    edPassword.PasswordChar := '*';
end;

procedure TFormStoreSecret.btOkClick(Sender: TObject);
var
  Name, User: string;
  Field: TWinControl;
begin
  Field := edPassword;
  Name := Trim(edName.Text);
  User := Trim(edUser.Text);
  try
    if FIsChange and (edPassword.Text = '') then
      ChangeSecretUser(Name, User)
    else
    begin
      if edName.Enabled then
        Field := edName;
      CheckSecretName(Name);
      Field := edPassword;
      if edPassword.Text = '' then
        raise Exception.Create(stdErrSecretEmpty);
      if edName.Enabled and HasSecretEntry(Name) and
        (MessageDlg(Format(stdSecretReplace, [Name]), mtConfirmation,
        [mbYes, mbNo], 0) <> mrYes) then
      begin
        ModalResult := mrNone;
        Exit;
      end;
      WriteSecret(Name, User, edPassword.Text);
    end;
  except
    on E: Exception do
    begin
      ModalResult := mrNone;
      MessageDlg(E.Message, mtInformation, [mbOK], 0);
      Field.SetFocus;
    end;
  end;
end;

end.
