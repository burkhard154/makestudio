(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Dialog "Extra / AI access...": scripts which AI tools can always run
-----------------------------------------------------------------------------*)

unit msApprovalList;

interface

uses
  System.SysUtils, System.Classes, System.UITypes, Vcl.Controls, Vcl.Forms,
  Vcl.StdCtrls, Vcl.ComCtrls, msLanguage;

type
  TFormApprovalList = class(TLocalizedForm)
    lbList: TLabel;
    lvScripts: TListView;
    lbInfo: TLabel;
    cbTool: TCheckBox;
    btDelete: TButton;
    btClose: TButton;
    procedure FormCreate(Sender: TObject);
    procedure btDeleteClick(Sender: TObject);
    procedure cbToolClick(Sender: TObject);
    procedure lvScriptsSelectItem(Sender: TObject; Item: TListItem;
      Selected: Boolean);
    procedure lvScriptsKeyDown(Sender: TObject; var Key: Word;
      Shift: TShiftState);
  private
    FIsFilling: Boolean;
    function SelectedFile: string;
    procedure ShowSelected;
    procedure FillList(AIndex: Integer);
  end;

procedure DlgApprovalList;

implementation

{$R *.dfm}

uses
  System.Math, msApproval, msMcpTools;

resourcestring
  stdAllowedValid = 'Valid';
  stdAllowedChanged = 'Changed, asks again';
  stdAllowedMissing = 'File is missing';

procedure DlgApprovalList;
var
  Form: TFormApprovalList;
begin
  Form := TFormApprovalList.Create(nil);
  try
    Form.ShowModal;
  finally
    Form.Free;
  end;
end;

function GetState(const AScript: TAllowedScript): string;
var
  Files: TScriptFiles;
begin
  if not FileExists(AScript.Filename) then
    Exit(stdAllowedMissing);
  Result := stdAllowedChanged;
  try
    Files := TScriptFiles.Create(AScript.Filename);
    try
      if IsAlwaysAllowed(Files) then
        Result := stdAllowedValid;
    finally
      Files.Free;
    end;
  except
    // the script or a part of it cannot be read any more
    on E: Exception do
      Result := stdAllowedChanged;
  end;
end;

procedure TFormApprovalList.FormCreate(Sender: TObject);
begin
  FillList(0);
end;

procedure TFormApprovalList.FillList(AIndex: Integer);
var
  Script: TAllowedScript;
  Item: TListItem;
begin
  lvScripts.Items.BeginUpdate;
  try
    lvScripts.Items.Clear;
    for Script in ListAllowedScripts do
    begin
      Item := lvScripts.Items.Add;
      Item.Caption := ExtractFileName(Script.Filename);
      Item.SubItems.Add(ExtractFilePath(Script.Filename));
      Item.SubItems.Add(DateToStr(Script.Date));
      Item.SubItems.Add(GetState(Script));
      Item.SubItems.Add(Script.Tool);
    end;
  finally
    lvScripts.Items.EndUpdate;
  end;
  if lvScripts.Items.Count > 0 then
  begin
    lvScripts.ItemIndex := EnsureRange(AIndex, 0, lvScripts.Items.Count - 1);
    lvScripts.Selected.Focused := True;
    lvScripts.Selected.MakeVisible(False);
  end;
  ShowSelected;
end;

function TFormApprovalList.SelectedFile: string;
begin
  Result := lvScripts.Selected.SubItems[0] + lvScripts.Selected.Caption;
end;

procedure TFormApprovalList.ShowSelected;
begin
  btDelete.Enabled := lvScripts.Selected <> nil;
  cbTool.Enabled := lvScripts.Selected <> nil;
  FIsFilling := True; // otherwise this would be a click
  cbTool.Checked := cbTool.Enabled and
    (lvScripts.Selected.SubItems[3] <> '');
  FIsFilling := False;
end;

procedure TFormApprovalList.cbToolClick(Sender: TObject);
begin
  if FIsFilling or (lvScripts.Selected = nil) then
    Exit;
  try
    OfferAllowedScript(SelectedFile, cbTool.Checked, McpToolNames);
  finally
    FillList(lvScripts.ItemIndex);
  end;
end;

procedure TFormApprovalList.lvScriptsSelectItem(Sender: TObject;
  Item: TListItem; Selected: Boolean);
begin
  // while the list is filled, the columns are not complete
  if lvScripts.Items.Count > 0 then
    ShowSelected;
end;

procedure TFormApprovalList.lvScriptsKeyDown(Sender: TObject; var Key: Word;
  Shift: TShiftState);
begin
  if (Key = vkDelete) and (Shift = []) then
    btDeleteClick(nil);
end;

procedure TFormApprovalList.btDeleteClick(Sender: TObject);
var
  Index: Integer;
begin
  // without a question: the user can allow the script again at any time
  if lvScripts.Selected = nil then
    Exit;
  Index := lvScripts.ItemIndex;
  RemoveAllowedScript(SelectedFile);
  FillList(Index);
  lvScripts.SetFocus;
end;

end.
