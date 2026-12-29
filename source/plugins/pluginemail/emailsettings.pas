unit emailsettings;

interface

uses
  Windows, Messages, SysUtils, Classes, Graphics, Controls, Forms,
  Dialogs, StdCtrls, msLanguage;

type
  TFormEmailSettings = class(TLocalizedForm)
    cxLabel2: TLabel;
    cxLabel4: TLabel;
    cxLabel3: TLabel;
    cxLabel5: TLabel;
    cxLabel6: TLabel;
    cxLabel7: TLabel;
    cxLabel8: TLabel;
    edMailserver: TEdit;
    edMailuser: TEdit;
    edMailpassword: TEdit;
    edMailSSLPort: TEdit;
    edMailSenderName: TEdit;
    edMailsenderaddress: TEdit;
    Label1: TLabel;
    btOk: TButton;
    btCancel: TButton;
    cbMailSSL: TComboBox;
    lbPasswordHint: TLabel;
    procedure btOkClick(Sender: TObject);
    procedure edMailuserChange(Sender: TObject);
  private
    { Private-Deklarationen }
  public
    { Public-Deklarationen }
  end;

procedure DlgEditEmailSettings;

implementation

uses PlginEmailvars, msSecrets;

resourcestring
  StrPasswordStored = 'Stored. Leave it empty to keep it';
  StrPasswordNone = 'Not stored yet';
  StrPasswordNoUser = 'Only with a user name';
  StrPort = 'The port must be a number from 1 to 65535.';

{$R *.dfm}

procedure DlgEditEmailSettings;
begin
  with TFormEmailSettings.Create(nil) do
    try
      LoadFromRegistry;
      edMailserver.Text := gMailServer;
      edMailuser.Text := gMailUserName;
      if gMailSSLPort > 0 then
        edMailSSLPort.Text := IntToStr(gMailSSLPort);
      edMailSenderName.Text := gMailSender;
      edMailsenderaddress.Text := gMailSenderAddress;
      cbMailSSL.ItemIndex := gMailSSLType;
      edMailuserChange(nil);
      if ShowModal = mrOk then
      begin
        gMailServer := edMailserver.Text;
        gMailUserName := Trim(edMailuser.Text);
        gMailSSLPort := StrToInt(Trim(edMailSSLPort.Text));
        gMailSender := edMailSenderName.Text;
        gMailSenderAddress := edMailsenderaddress.Text;
        gMailSSLType := cbMailSSL.ItemIndex;
        SaveToRegistry;
      end;
    finally
      Free;
    end;
end;

procedure TFormEmailSettings.edMailuserChange(Sender: TObject);
begin
  edMailpassword.Enabled := Trim(edMailuser.Text) <> '';
  if not edMailpassword.Enabled then
    lbPasswordHint.Caption := StrPasswordNoUser
  else if IsSecretStored(EmailSecretName) then
    lbPasswordHint.Caption := StrPasswordStored
  else
    lbPasswordHint.Caption := StrPasswordNone;
end;

procedure TFormEmailSettings.btOkClick(Sender: TObject);
var
  Port: Integer;
  User: string;
begin
  if not TryStrToInt(Trim(edMailSSLPort.Text), Port) or (Port < 1) or
    (Port > 65535) then
  begin
    ModalResult := mrNone;
    MessageDlg(StrPort, mtInformation, [mbOK], 0);
    edMailSSLPort.SetFocus;
    Exit;
  end;

  User := Trim(edMailuser.Text);
  try
    if User = '' then
      DeleteSecret(EmailSecretName) // it is no longer needed
    else if edMailpassword.Text <> '' then
      WriteSecret(EmailSecretName, User, edMailpassword.Text)
    else if HasSecretEntry(EmailSecretName) then
      ChangeSecretUser(EmailSecretName, User);
  except
    on E: Exception do
    begin
      ModalResult := mrNone;
      MessageDlg(E.Message, mtError, [mbOK], 0);
    end;
  end;
end;

end.
