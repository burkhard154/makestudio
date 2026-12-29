(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Dialog "Extra / AI services...": the AI services of the user, see doc/ai.md
-----------------------------------------------------------------------------*)

unit msAiServiceList;

interface

uses
  System.SysUtils, System.Classes, System.UITypes, Vcl.Controls, Vcl.Forms,
  Vcl.StdCtrls, Vcl.ComCtrls, Vcl.Dialogs, msAiServices, msLanguage;

type
  TFormAiServiceList = class(TLocalizedForm)
    lbList: TLabel;
    lvServices: TListView;
    btAdd: TButton;
    btChange: TButton;
    btRemove: TButton;
    btDefault: TButton;
    btTest: TButton;
    lbLimit: TLabel;
    edLimit: TEdit;
    lbLimitHint: TLabel;
    lbInfo: TLabel;
    btClose: TButton;
    procedure FormCreate(Sender: TObject);
    procedure FormCloseQuery(Sender: TObject; var CanClose: Boolean);
    procedure btAddClick(Sender: TObject);
    procedure btChangeClick(Sender: TObject);
    procedure btRemoveClick(Sender: TObject);
    procedure btDefaultClick(Sender: TObject);
    procedure btTestClick(Sender: TObject);
    procedure lvServicesSelectItem(Sender: TObject; Item: TListItem;
      Selected: Boolean);
    procedure lvServicesKeyDown(Sender: TObject; var Key: Word;
      Shift: TShiftState);
  private
    FSettings: TAiSettings;
    FIsTesting: Boolean;
    procedure FillList(const ASelected: string; AIndex: Integer = 0);
    procedure UpdateButtons;
    function GetSelected(out AService: TAiService): Boolean;
  end;

procedure DlgAiServiceList;

implementation

{$R *.dfm}

uses
  System.Math, msAiClient, msAiCommands, msEditAiService;

resourcestring
  stdAiListDefault = '%s (default)';
  stdAiListNoKey = 'missing';
  stdAiListKey = 'stored';
  stdAiListEnvironment = 'environment';
  stdAiListRemove = 'Remove the AI service "%s" and its key? Programs which ' +
    'need it can no longer run.';
  stdAiListTesting = 'Waiting for the answer of "%s"...';
  stdAiListWorks = 'The service "%s" works. Model: %s';
  stdAiListCancel = 'Cancel';

procedure DlgAiServiceList;
var
  Form: TFormAiServiceList;
begin
  Form := TFormAiServiceList.Create(nil);
  try
    Form.FillList('');
    Form.edLimit.Text := IntToStr(Form.FSettings.Limit);
    Form.ShowModal;
  finally
    Form.Free;
  end;
end;

procedure TFormAiServiceList.FormCreate(Sender: TObject);
begin
  edLimit.MaxLength := Length(IntToStr(MaxAiLimit));
end;

// Selects the name, or the position if the name is not in the list
procedure TFormAiServiceList.FillList(const ASelected: string;
  AIndex: Integer);
var
  Service: TAiService;
  Item: TListItem;
begin
  FSettings := LoadAiSettings;
  lvServices.Items.BeginUpdate;
  try
    lvServices.Items.Clear;
    for Service in FSettings.Services do
    begin
      Item := lvServices.Items.Add;
      if SameText(Service.Name, FSettings.Default) then
        Item.Caption := Format(stdAiListDefault, [Service.Name])
      else
        Item.Caption := Service.Name;
      Item.SubItems.Add(Service.Address);
      Item.SubItems.Add(Service.Model);
      if Service.IsFromEnvironment then
        Item.SubItems.Add(stdAiListEnvironment)
      else if not Service.HasKey then
        Item.SubItems.Add('')
      else if HasAiKey(Service) then
        Item.SubItems.Add(stdAiListKey)
      else
        Item.SubItems.Add(stdAiListNoKey);
      if SameText(Service.Name, ASelected) then
        AIndex := Item.Index;
    end;
  finally
    lvServices.Items.EndUpdate;
  end;
  if lvServices.Items.Count > 0 then
  begin
    lvServices.ItemIndex := EnsureRange(AIndex, 0, lvServices.Items.Count - 1);
    lvServices.Selected.Focused := True;
    lvServices.Selected.MakeVisible(False);
  end;
  UpdateButtons;
end;

function TFormAiServiceList.GetSelected(out AService: TAiService): Boolean;
begin
  AService := Default (TAiService);
  Result := (lvServices.ItemIndex >= 0) and
    (lvServices.ItemIndex < Length(FSettings.Services));
  if Result then
    AService := FSettings.Services[lvServices.ItemIndex];
end;

procedure TFormAiServiceList.UpdateButtons;
var
  Service: TAiService;
  IsSelected, IsOwn: Boolean;
begin
  IsSelected := GetSelected(Service) and not FIsTesting;
  // environment variables can only be changed where they were set
  IsOwn := IsSelected and not Service.IsFromEnvironment;
  btAdd.Enabled := not FIsTesting;
  lvServices.Enabled := not FIsTesting;
  edLimit.Enabled := not FIsTesting;
  btChange.Enabled := IsOwn;
  btRemove.Enabled := IsOwn;
  btDefault.Enabled := IsOwn and not SameText(Service.Name,
    FSettings.Default);
  btTest.Enabled := IsSelected;
end;

procedure TFormAiServiceList.lvServicesSelectItem(Sender: TObject;
  Item: TListItem; Selected: Boolean);
begin
  UpdateButtons;
end;

procedure TFormAiServiceList.lvServicesKeyDown(Sender: TObject; var Key: Word;
  Shift: TShiftState);
begin
  if (Key = vkDelete) and (Shift = []) then
    btRemoveClick(nil);
end;

procedure TFormAiServiceList.btAddClick(Sender: TObject);
var
  Name: string;
begin
  if DlgAddAiService(Name) then
    FillList(Name);
  lvServices.SetFocus;
end;

procedure TFormAiServiceList.btChangeClick(Sender: TObject);
var
  Service: TAiService;
begin
  if not GetSelected(Service) or Service.IsFromEnvironment then
    Exit;
  if DlgChangeAiService(Service) then
    FillList(Service.Name);
  lvServices.SetFocus;
end;

procedure TFormAiServiceList.btRemoveClick(Sender: TObject);
var
  Service: TAiService;
  Index: Integer;
begin
  if not GetSelected(Service) or Service.IsFromEnvironment then
    Exit;
  Index := lvServices.ItemIndex;
  if MessageDlg(Format(stdAiListRemove, [Service.Name]), mtConfirmation,
    [mbYes, mbNo], 0, mbNo) = mrYes then
  begin
    RemoveAiService(Service.Name);
    FillList('', Index);
  end;
  lvServices.SetFocus;
end;

procedure TFormAiServiceList.btDefaultClick(Sender: TObject);
var
  Service: TAiService;
begin
  if not GetSelected(Service) then
    Exit;
  SetDefaultAiService(Service.Name);
  FillList(Service.Name);
  lvServices.SetFocus;
end;

procedure TFormAiServiceList.btTestClick(Sender: TObject);
var
  Service: TAiService;
  Info, CloseCaption, Text: string;
  Kind: TMsgDlgType;
begin
  if FIsTesting or not GetSelected(Service) then
    Exit;
  Info := lbInfo.Caption;
  CloseCaption := btClose.Caption;
  Kind := mtInformation;
  FIsTesting := True;
  try
    UpdateButtons;
    lbInfo.Caption := Format(stdAiListTesting, [Service.Name]);
    btClose.Caption := stdAiListCancel;
    btClose.SetFocus;
    try
      Text := Format(stdAiListWorks, [Service.Name,
        TestAiService(Service.Name,
        function: Boolean
        begin
          // the button, Esc or the title bar
          Result := (ModalResult <> mrNone) or Application.Terminated;
        end,
        procedure(AText: string)
        begin
        end)]);
    except
      on EAiCanceled do
        Text := '';
      on E: Exception do
      begin
        Kind := mtError;
        Text := E.Message;
      end;
    end;
  finally
    FIsTesting := False;
    if not Application.Terminated then
      ModalResult := mrNone; // it was only for the test
    lbInfo.Caption := Info;
    btClose.Caption := CloseCaption;
    UpdateButtons;
  end;
  if Text <> '' then
    MessageDlg(Text, Kind, [mbOK], 0);
  if not Application.Terminated then
    lvServices.SetFocus;
end;

procedure TFormAiServiceList.FormCloseQuery(Sender: TObject;
  var CanClose: Boolean);
var
  Limit: Integer;
begin
  if Trim(edLimit.Text) = IntToStr(FSettings.Limit) then
    Exit;
  try
    if not TryStrToInt(Trim(edLimit.Text), Limit) then
      Limit := 0;
    SetAiLimit(Limit);
  except
    on E: Exception do
    begin
      CanClose := False;
      MessageDlg(E.Message, mtInformation, [mbOK], 0);
      edLimit.SetFocus;
    end;
  end;
end;

end.
