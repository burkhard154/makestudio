(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Dialog for one AI service: provider, address, model and key
-----------------------------------------------------------------------------*)

unit msEditAiService;

interface

uses
  System.SysUtils, System.Classes, System.UITypes, Vcl.Controls, Vcl.Forms,
  Vcl.StdCtrls, Vcl.Dialogs, msAiServices, msLanguage;

type
  TFormEditAiService = class(TLocalizedForm)
    lbInfo: TLabel;
    lbProvider: TLabel;
    cbProvider: TComboBox;
    lbName: TLabel;
    edName: TEdit;
    lbNameHint: TLabel;
    lbAddress: TLabel;
    edAddress: TEdit;
    lbModel: TLabel;
    edModel: TEdit;
    lbModelHint: TLabel;
    cbKey: TCheckBox;
    edKey: TEdit;
    lbKeyHint: TLabel;
    cbShow: TCheckBox;
    lbPrivacy: TLabel;
    btOk: TButton;
    btCancel: TButton;
    procedure cbProviderChange(Sender: TObject);
    procedure cbShowClick(Sender: TObject);
    procedure FieldChange(Sender: TObject);
    procedure btOkClick(Sender: TObject);
  private
    FIsChange: Boolean;
    FOld: TAiService;
    FName: string;
    function GetKind: TAiKind;
    function IsKeyKept: Boolean;
    procedure UpdateFields;
  end;

// AName: name of the new service
function DlgAddAiService(out AName: string): Boolean;
// A stored key is never shown
function DlgChangeAiService(const AService: TAiService): Boolean;

implementation

{$R *.dfm}

const
  // order in the DFM
  piClaude = 0;
  piOpenAI = 1;
  piOtherOpenAI = 2;
  piOtherClaude = 3;

resourcestring
  stdAiServiceChange = 'Change AI service';
  stdAiServiceReplace = 'The AI service "%s" is already set up. Replace it?';
  stdAiServiceKeyMissing = 'Enter the key. You create it in your account at ' +
    'the provider.';
  stdAiServiceKeyAddress = 'Enter the key again. The stored one is only for ' +
    'the former address.';
  stdAiServiceKeyKept = 'Empty: the stored one is kept';
  stdAiServiceModelDefault = 'Empty: %s';
  stdAiServiceModelRequired = 'As the provider calls it';
  stdAiServicePrivacy = 'Programs with "Ask AI" and "Extract with AI" send ' +
    'their task and text to this address. How long they are kept there ' +
    'depends on the provider and your contract.';
  stdAiServiceRetention = ' The model %s requires that they are kept for 30 ' +
    'days.';

function DlgAddAiService(out AName: string): Boolean;
var
  Form: TFormEditAiService;
begin
  Form := TFormEditAiService.Create(nil);
  try
    Form.cbProvider.ItemIndex := piClaude;
    Form.cbProviderChange(nil);
    Result := Form.ShowModal = mrOk;
    AName := Form.FName;
  finally
    Form.Free;
  end;
end;

function DlgChangeAiService(const AService: TAiService): Boolean;
var
  Form: TFormEditAiService;
begin
  Form := TFormEditAiService.Create(nil);
  try
    Form.FIsChange := True;
    Form.FOld := AService;
    Form.Caption := stdAiServiceChange;
    if AService.Kind = akClaude then
    begin
      if SameText(AService.Address, ClaudeAddress) then
        Form.cbProvider.ItemIndex := piClaude
      else
        Form.cbProvider.ItemIndex := piOtherClaude;
    end
    else if SameText(AService.Address, OpenAIAddress) then
      Form.cbProvider.ItemIndex := piOpenAI
    else
      Form.cbProvider.ItemIndex := piOtherOpenAI;
    Form.edName.Text := AService.Name;
    Form.edAddress.Text := AService.Address;
    Form.edModel.Text := AService.Model;
    Form.cbKey.Checked := AService.HasKey;
    Form.UpdateFields;
    Form.ActiveControl := Form.edModel;
    Result := Form.ShowModal = mrOk;
  finally
    Form.Free;
  end;
end;

function TFormEditAiService.GetKind: TAiKind;
begin
  if cbProvider.ItemIndex in [piClaude, piOtherClaude] then
    Result := akClaude
  else
    Result := akOpenAI;
end;

procedure TFormEditAiService.cbProviderChange(Sender: TObject);
begin
  case cbProvider.ItemIndex of
    piClaude:
      edAddress.Text := ClaudeAddress;
    piOpenAI:
      edAddress.Text := OpenAIAddress;
  else
    if SameText(edAddress.Text, ClaudeAddress) or
      SameText(edAddress.Text, OpenAIAddress) then
      edAddress.Text := '';
  end;
  // a name which was entered stays
  if not FIsChange and ((edName.Text = '') or
    SameText(edName.Text, ClaudeName) or SameText(edName.Text, OpenAIName))
  then
    case cbProvider.ItemIndex of
      piClaude:
        edName.Text := ClaudeName;
      piOpenAI:
        edName.Text := OpenAIName;
    else
      edName.Text := '';
    end;
  // most of the others are programs on this computer
  cbKey.Checked := cbProvider.ItemIndex <> piOtherOpenAI;
  UpdateFields;
end;

// The key belongs to the address it was entered for
function TFormEditAiService.IsKeyKept: Boolean;
var
  Service: TAiService;
begin
  Service := FOld;
  Service.Kind := GetKind;
  Service.Address := edAddress.Text;
  Result := FIsChange and FOld.HasKey and HasAiKey(FOld) and
    IsSameAiAddress(FOld, Service);
end;

procedure TFormEditAiService.UpdateFields;
var
  Text: string;
begin
  edName.Enabled := not FIsChange;
  lbNameHint.Visible := not FIsChange;
  edAddress.Enabled := cbProvider.ItemIndex in [piOtherOpenAI, piOtherClaude];
  if GetKind = akClaude then
    lbModelHint.Caption := Format(stdAiServiceModelDefault, [ClaudeModel])
  else
    lbModelHint.Caption := stdAiServiceModelRequired;
  cbKey.Enabled := GetKind <> akClaude;
  if not cbKey.Enabled then
    cbKey.Checked := True;
  edKey.Enabled := cbKey.Checked;
  cbShow.Enabled := cbKey.Checked;
  lbKeyHint.Caption := stdAiServiceKeyKept;
  lbKeyHint.Visible := cbKey.Checked and IsKeyKept;

  Text := stdAiServicePrivacy;
  if (GetKind = akClaude) and ((Trim(edModel.Text) = '') or
    SameText(Trim(edModel.Text), ClaudeModel)) then
    Text := Text + Format(stdAiServiceRetention, [ClaudeModel]);
  lbPrivacy.Caption := Text;
end;

procedure TFormEditAiService.FieldChange(Sender: TObject);
begin
  UpdateFields;
end;

procedure TFormEditAiService.cbShowClick(Sender: TObject);
begin
  if cbShow.Checked then
    edKey.PasswordChar := #0
  else
    edKey.PasswordChar := '*';
end;

procedure TFormEditAiService.btOkClick(Sender: TObject);
var
  Service, Other: TAiService;
  Key: string;
  Field: TWinControl;
begin
  Service := Default (TAiService);
  Service.Name := Trim(edName.Text);
  Service.Kind := GetKind;
  Service.Address := edAddress.Text;
  Service.Model := edModel.Text;
  Service.HasKey := cbKey.Checked;
  Key := '';
  if cbKey.Checked then
    Key := Trim(edKey.Text);

  Field := edName;
  try
    CheckAiName(Service.Name);
    Field := edAddress;
    CheckAiAddress(Service);
    Field := edModel;
    CheckAiService(Service);
    Field := edKey;
    CheckAiKey(Key);
    if Service.HasKey and (Key = '') and not IsKeyKept then
      if FIsChange and FOld.HasKey and HasAiKey(FOld) then
        raise EAiError.Create(stdAiServiceKeyAddress)
      else
        raise EAiError.Create(stdAiServiceKeyMissing);

    if not FIsChange and LoadAiSettings.Find(Service.Name, Other) and
      not Other.IsFromEnvironment and
      (MessageDlg(Format(stdAiServiceReplace, [Service.Name]), mtConfirmation,
      [mbYes, mbNo], 0) <> mrYes) then
    begin
      ModalResult := mrNone;
      Exit;
    end;
    SaveAiService(Service, Key, FIsChange);
    FName := Service.Name;
  except
    on E: Exception do
    begin
      ModalResult := mrNone;
      MessageDlg(E.Message, mtInformation, [mbOK], 0);
      if Field.CanFocus then
        Field.SetFocus;
    end;
  end;
end;

end.
