unit PlginEmailvars;

interface

uses
   system.classes, System.Win.Registry, system.SysUtils, makestudio_TLB, msSecrets, msPluginSettings,
            IdSMTPServer,  IdExplicitTLSClientServerBase,
   IdSMTPBase, IdSMTP, IdMessage, IdIOHandlerStack, IdSSL, IdSSLOpenSSL;

var
  MakeStudio: IJApplication;
  FCanceled: Boolean = False;

  //Mail - Vars
  gMailServer:String='';
  gMailUserName:String='';
  gMailSSLType:Integer = 0;
  gMailSSLPort:Integer = 0;
  gMailSender:String='';
  gMailSenderAddress:String='';

  _IdSMTP1: TIdSMTP;
  _IdMessage1: TIdMessage;
  _IdSSLIOHandlerSocketOpenSSL1 : TIdSSLIOHandlerSocketOpenSSL;

resourcestring
  struPluginName   = 'Email-Plugin';
  struPluginAuthor = 'Steffen Hornig';
  struPluginHint   = 'Plugin for sending emails';
  stCategory       = 'Network';
  StrPasswordMissing = 'The password of the mail server is not stored. Enter it in the menu "Extra / Network / Email".';
  StrPasswordNotMoved = 'The password of the mail server cannot be moved from the registry to Windows: ';

procedure LoadSettings;
procedure SaveSettings;

// Older versions stored the password unencrypted in the registry
procedure MovePasswordFromRegistry;

// Raises an exception if the password is needed and not stored
procedure SetupSmtp;

const
  // Name of the password in Windows
  EmailSecretName = 'email-plugin';

  ctRecipient = 'Recipient';
  ctSubject   = 'Subject';
  ctMessage   = 'Message';

implementation

const
  Section = 'plugins\email';

// Only version 4 and older ones wrote the password into the registry
function GetRegistryKey:string;
begin
  Result := MakeStudio.ApplicationRegKey + '\' + Section;
end;

procedure MovePasswordFromRegistry;
const
  ValueName = 'password';
var
  r : TRegistry;
  Password: string;
begin
  // from a stick, nothing is changed on the computer
  if IsPortableApplication(MakeStudio) then
    Exit;
  r := TRegistry.Create;
  try
    if not r.KeyExists(GetRegistryKey) or not r.OpenKey(GetRegistryKey, False) or
      not r.ValueExists(ValueName) then
      Exit;
    try
      Password := r.ReadString(ValueName);
      // An older version wrote it, so it is newer than a stored one
      if Password <> '' then
      begin
        WriteSecret(EmailSecretName, r.ReadString('username'), Password);
        if not HasSecretEntry(EmailSecretName) then
          Exit;
      end;
      r.DeleteValue(ValueName);
    except
      // it stays in the registry until the next start
      on E: Exception do
        MakeStudio.LogMessage(StrPasswordNotMoved + E.Message);
    end;
  finally
    r.Free;
  end;
end;

procedure SetupSmtp;
var
  Secret: TSecret;
begin
  Secret := Default(TSecret);
  // without a user name the plugin does not sign in
  if (gMailUserName <> '') and not ReadSecret(EmailSecretName, Secret) then
    raise Exception.Create(StrPasswordMissing);
  _IdSMTP1.IOHandler := _IdSSLIOHandlerSocketOpenSSL1;
  _IdSMTP1.Username := gMailUserName;
  _IdSMTP1.Password := Secret.Password;
  _IdSMTP1.Host     := gMailServer;
  _IdSMTP1.Port     := gMailSSLPort;
  _IdSMTP1.HeloName := gMailSender;

  if gMailSSLType <> 0 then
    _IdSMTP1.UseTLS   := utUseExplicitTLS
  else
    _IdSMTP1.UseTLS   := utNoTLSSupport;
end;

procedure LoadSettings;
begin
  gMailServer := ReadPluginSetting(MakeStudio, Section, 'mailserver', '');
  gMailUserName := ReadPluginSetting(MakeStudio, Section, 'username', '');
  gMailSender := ReadPluginSetting(MakeStudio, Section, 'sender', '');
  gMailSenderAddress := ReadPluginSetting(MakeStudio, Section, 'senderaddress', '');
  gMailSSLPort := ReadPluginNumber(MakeStudio, Section, 'port', gMailSSLPort);
  gMailSSLType := ReadPluginNumber(MakeStudio, Section, 'ssltype', gMailSSLType);
end;

procedure SaveSettings;
begin
  WritePluginSetting(MakeStudio, Section, 'mailserver', gMailServer);
  WritePluginSetting(MakeStudio, Section, 'username', gMailUserName);
  WritePluginSetting(MakeStudio, Section, 'sender', gMailSender);
  WritePluginSetting(MakeStudio, Section, 'senderaddress', gMailSenderAddress);
  WritePluginSetting(MakeStudio, Section, 'port', gMailSSLPort);
  WritePluginSetting(MakeStudio, Section, 'ssltype', gMailSSLType);
end;


initialization
  _IdSMTP1    := TIdSMTP.Create(nil);
  _IdMessage1 := TIdMessage.Create(nil);
  _IdSSLIOHandlerSocketOpenSSL1 := TIdSSLIOHandlerSocketOpenSSL.Create(nil);

finalization
  _IdSMTP1.Free;
  _IdMessage1.Free;
  _IdSSLIOHandlerSocketOpenSSL1.Free;

end.
