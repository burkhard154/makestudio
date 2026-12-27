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
  Vcl.StdCtrls, Vcl.ComCtrls;

type
  TFormApprovalList = class(TForm)
    lbList: TLabel;
    lvScripts: TListView;
    lbInfo: TLabel;
    btDelete: TButton;
    btClose: TButton;
    procedure FormCreate(Sender: TObject);
    procedure btDeleteClick(Sender: TObject);
    procedure lvScriptsSelectItem(Sender: TObject; Item: TListItem;
      Selected: Boolean);
    procedure lvScriptsKeyDown(Sender: TObject; var Key: Word;
      Shift: TShiftState);
  private
    procedure FillList(AIndex: Integer);
  end;

procedure DlgApprovalList;

implementation

{$R *.dfm}

uses
  System.Math, msApproval;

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
    end;
  finally
    lvScripts.Items.EndUpdate;
  end;
  if lvScripts.Items.Count > 0 then
  begin
    lvScripts.ItemIndex := EnsureRange(AIndex, 0, lvScripts.Items.Count - 1);
    lvScripts.Selected.Focused := True;
  end;
  btDelete.Enabled := lvScripts.Selected <> nil;
end;

procedure TFormApprovalList.lvScriptsSelectItem(Sender: TObject;
  Item: TListItem; Selected: Boolean);
begin
  btDelete.Enabled := lvScripts.Selected <> nil;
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
  RemoveAllowedScript(lvScripts.Selected.SubItems[0] +
    lvScripts.Selected.Caption);
  FillList(Index);
  lvScripts.SetFocus;
end;

end.
