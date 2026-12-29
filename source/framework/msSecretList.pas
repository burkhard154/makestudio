(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Dialog "Extra / Passwords...": the stored passwords of the user
-----------------------------------------------------------------------------*)

unit msSecretList;

interface

uses
  System.SysUtils, System.Classes, System.UITypes, Vcl.Controls, Vcl.Forms,
  Vcl.StdCtrls, Vcl.ComCtrls, Vcl.Dialogs, msLanguage;

type
  TFormSecretList = class(TLocalizedForm)
    lbList: TLabel;
    lvSecrets: TListView;
    lbInfo: TLabel;
    btAdd: TButton;
    btChange: TButton;
    btDelete: TButton;
    btClose: TButton;
    procedure FormCreate(Sender: TObject);
    procedure btAddClick(Sender: TObject);
    procedure btChangeClick(Sender: TObject);
    procedure btDeleteClick(Sender: TObject);
    procedure lvSecretsSelectItem(Sender: TObject; Item: TListItem;
      Selected: Boolean);
    procedure lvSecretsKeyDown(Sender: TObject; var Key: Word;
      Shift: TShiftState);
  private
    procedure FillList(const ASelected: string; AIndex: Integer = 0);
    procedure UpdateButtons;
  end;

procedure DlgSecretList;

implementation

{$R *.dfm}

uses
  System.Math, msSecrets, msStoreSecret;

resourcestring
  stdSecretDelete =
    'Delete the password "%s"? Programs which need it can no longer run.';

procedure DlgSecretList;
var
  Form: TFormSecretList;
begin
  Form := TFormSecretList.Create(nil);
  try
    Form.ShowModal;
  finally
    Form.Free;
  end;
end;

procedure TFormSecretList.FormCreate(Sender: TObject);
begin
  FillList('');
end;

// Selects the name, or the position if the name is not in the list
procedure TFormSecretList.FillList(const ASelected: string; AIndex: Integer);
var
  Name: string;
  Item: TListItem;
begin
  lvSecrets.Items.BeginUpdate;
  try
    lvSecrets.Items.Clear;
    for Name in ListSecrets do
    begin
      Item := lvSecrets.Items.Add;
      Item.Caption := Name;
      Item.SubItems.Add(GetSecretUser(Name));
      if SameText(Name, ASelected) then
        AIndex := Item.Index;
    end;
  finally
    lvSecrets.Items.EndUpdate;
  end;
  if lvSecrets.Items.Count > 0 then
  begin
    lvSecrets.ItemIndex := EnsureRange(AIndex, 0, lvSecrets.Items.Count - 1);
    lvSecrets.Selected.Focused := True;
    lvSecrets.Selected.MakeVisible(False);
  end;
  UpdateButtons;
end;

procedure TFormSecretList.UpdateButtons;
begin
  btChange.Enabled := lvSecrets.Selected <> nil;
  btDelete.Enabled := lvSecrets.Selected <> nil;
end;

procedure TFormSecretList.lvSecretsSelectItem(Sender: TObject;
  Item: TListItem; Selected: Boolean);
begin
  UpdateButtons;
end;

procedure TFormSecretList.lvSecretsKeyDown(Sender: TObject; var Key: Word;
  Shift: TShiftState);
begin
  if (Key = vkDelete) and (Shift = []) then
    btDeleteClick(nil);
end;

procedure TFormSecretList.btAddClick(Sender: TObject);
var
  Name: string;
begin
  Name := '';
  if DlgAddSecret(Name) then
    FillList(Name);
  lvSecrets.SetFocus;
end;

procedure TFormSecretList.btChangeClick(Sender: TObject);
var
  Name: string;
begin
  if lvSecrets.Selected = nil then
    Exit;
  Name := lvSecrets.Selected.Caption;
  if DlgChangeSecret(Name) then
    FillList(Name);
  lvSecrets.SetFocus;
end;

procedure TFormSecretList.btDeleteClick(Sender: TObject);
var
  Index: Integer;
  Name: string;
begin
  if lvSecrets.Selected = nil then
    Exit;
  Index := lvSecrets.ItemIndex;
  Name := lvSecrets.Selected.Caption;
  if MessageDlg(Format(stdSecretDelete, [Name]), mtConfirmation,
    [mbYes, mbNo], 0, mbNo) = mrYes then
  begin
    DeleteSecret(Name);
    FillList('', Index);
  end;
  lvSecrets.SetFocus;
end;

end.
