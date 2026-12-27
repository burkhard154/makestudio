  (* -----------------------------------------------------------------------------
  The contents of this file are subject to the Mozilla Public License
  Version 1.1 (the "License"); you may not use this file except in compliance
  with the License. You may obtain a copy of the License at
  http://www.mozilla.org/MPL/MPL-1.1.html

  Software distributed under the License is distributed on an "AS IS" basis,
  WITHOUT WARRANTY OF ANY KIND, either expressed or implied. See the License for
  the specific language governing rights and limitations under the License.

  The Original Code is: delphi32_Actions.pas

  The Initial Developer of the original code (JEDI VCS) is:
  Burkhard Schranz (burkhard.schranz@optimeas.de)

  Componentes and used code which is used in this code are explictly stated to
  be copyright of the respective author(s).

  Last Modified: see History

  Known Issues:
  -----------------------------------------------------------------------------

  Unit history:

  2005/01/04  BSchranz  - Plugin created
  2005/02/04  USchuster - preparations for check in

  ----------------------------------------------------------------------------- *)

unit wizard_Actions;

{$I jedi.inc}

interface

uses
  Windows, Messages, SysUtils, Classes, Graphics, Controls, Forms,
  Dialogs, ActnList, ImgList, makestudio_TLB, wizard_vars, ActiveX, AxCtrls,
  JvBaseDlg, JvBrowseFolder, JclShell, System.Actions, System.ImageList,
  msPluginWizardCommon;

type
  TForm3 = class(TForm, IActionCallback)
    ActionList1: TActionList;
    ImageList1: TImageList;
    acNewDelphiPlugin: TAction;
    acNewDelphiCommand: TAction;
    acNewCSPlugin: TAction;
    acNewCSCommand: TAction;
    BrowseFolder: TJvBrowseForFolderDialog;
    SaveDelphiModule: TSaveDialog;
    SaveCSharpCommand: TSaveDialog;
    procedure acNewDelphiPluginExecute(Sender: TObject);
    procedure acNewDelphiCommandExecute(Sender: TObject);
    procedure acNewCSPluginExecute(Sender: TObject);
    procedure acNewCSCommandExecute(Sender: TObject);
  private
    procedure NewPlugin(AKind: TMakeStudioPluginWizardKind);
  public
    procedure Execute(const Action: WideString); safecall;
    procedure RegisterActions;
  end;

var
  Form3: TForm3;

procedure GetPictureFromImageList(AImages: TImageList; AIndex: Integer; out APic: Picture);

implementation

{$R *.dfm}

uses msPluginWizardOptions, msPluginWizardNewCommandOptions, wizard_generate;

resourcestring
  StrProjectFileAlready = 'Project file already exists. Overwrite?';
  StrSourceCodeCreated = 'Source code in "%s" created. Do you want to open the folder';

procedure GetPictureFromImageList(AImages: TImageList; AIndex: Integer; out APic: Picture);
var
  pic: TPicture;
begin
  pic := TPicture.Create;
  try
    AImages.GetBitmap(AIndex, pic.Bitmap);
    GetOlePicture(pic, APic);
  finally
    pic.Free;
  end;
end;

// The images are not part of the source code
procedure SaveImage(ABitmap: TBitmap; const AFolder, AFilename: string);
begin
  if not ABitmap.Empty then
    ABitmap.SaveToFile(IncludeTrailingPathDelimiter(AFolder) + AFilename);
end;

procedure AskOpenFolder(const AFolder: string);
begin
  if MessageDlg(Format(StrSourceCodeCreated, [AFolder]), mtConfirmation,
    mbYesNo, 0) = mrYes then
    OpenFolder(AFolder);
end;

procedure TForm3.NewPlugin(AKind: TMakeStudioPluginWizardKind);
var
  ParameterList: TStringList;
  BmpCommand, BmpAction: TBitmap;
  ProjectFile, Folder: string;
begin
  ParameterList := TStringList.Create;
  BmpCommand := TBitmap.Create;
  BmpAction := TBitmap.Create;
  try
    if not GetPluginOptions(AKind, ParameterList, BmpCommand, BmpAction) or
      not BrowseFolder.Execute then
      Exit;
    Folder := BrowseFolder.Directory;
    if AKind = wkCSharp then
      ProjectFile := CSharpProjectFile(Folder, ParameterList)
    else
      ProjectFile := DelphiProjectFile(Folder, ParameterList);
    if FileExists(ProjectFile) and (MessageDlg(StrProjectFileAlready,
      mtConfirmation, mbYesNo, 0) <> mrYes) then
      Exit;

    if AKind = wkCSharp then
      CreateCSharpPlugin(Folder, ParameterList)
    else
      CreateDelphiPlugin(Folder, ParameterList);
    SaveImage(BmpCommand, Folder, 'command.bmp');
    if ParameterList.Values['BLOCKMENUACTION'] <> '0' then
      SaveImage(BmpAction, Folder, 'action.bmp');
    AskOpenFolder(Folder);
  finally
    ParameterList.Free;
    BmpCommand.Free;
    BmpAction.Free;
  end;
end;

procedure TForm3.acNewCSPluginExecute(Sender: TObject);
begin
  NewPlugin(wkCSharp);
end;

procedure TForm3.acNewDelphiPluginExecute(Sender: TObject);
begin
  NewPlugin(wkDelphiWin32VCL);
end;

procedure TForm3.acNewCSCommandExecute(Sender: TObject);
var
  ParameterList: TStringList;
  BmpCommand: TBitmap;
begin
  ParameterList := TStringList.Create;
  BmpCommand := TBitmap.Create;
  try
    if not GetNewCommandOptions(wkCSharp, ParameterList, BmpCommand) then
      Exit;
    SaveCSharpCommand.FileName := ParameterList.Values['COMMANDIDENTIFIER'];
    if not SaveCSharpCommand.Execute then
      Exit;
    CreateCSharpCommand(SaveCSharpCommand.FileName, ParameterList);
    AskOpenFolder(ExtractFilePath(SaveCSharpCommand.FileName));
  finally
    ParameterList.Free;
    BmpCommand.Free;
  end;
end;

procedure TForm3.acNewDelphiCommandExecute(Sender: TObject);
var
  ParameterList: TStringList;
  BmpCommand: TBitmap;
  ModuleFile: string;
begin
  ParameterList := TStringList.Create;
  BmpCommand := TBitmap.Create;
  try
    if not GetNewCommandOptions(wkDelphiWin32VCL, ParameterList, BmpCommand)
    then
      Exit;
    SaveDelphiModule.FileName := ParameterList.Values['COMMANDIDENTIFIER'];
    SaveDelphiModule.Title := 'Save Command File';
    if not SaveDelphiModule.Execute then
      Exit;
    ModuleFile := SaveDelphiModule.FileName;
    SaveDelphiModule.FileName := 'Edit' +
      ParameterList.Values['COMMANDIDENTIFIER'];
    SaveDelphiModule.Title := 'Save Edit Command File';
    if not SaveDelphiModule.Execute then
      Exit;

    CreateDelphiCommand(ModuleFile, SaveDelphiModule.FileName, ParameterList);
    SaveImage(BmpCommand, ExtractFilePath(ModuleFile),
      ParameterList.Values['COMMANDIDENTIFIER'] + '.bmp');
    AskOpenFolder(ExtractFilePath(ModuleFile));
  finally
    ParameterList.Free;
    BmpCommand.Free;
  end;
end;

procedure TForm3.Execute(const Action: WideString);
var
  I: Integer;
begin
  for I := 0 to ActionList1.ActionCount - 1 do
    if CompareText(Action, ActionList1.Actions[I].Name) = 0 then
    begin
      try
        ActionList1.Actions[I].Execute;
      except
        on E: Exception do
          MessageDlg(E.Message, mtError, [mbOk], 0);
      end;
    end;
end;

procedure TForm3.RegisterActions;
var
  I: Integer;
  P: Picture;
begin
  for I := 0 to ActionList1.ActionCount - 1 do
  begin
    P := nil;
    if TAction(ActionList1.Actions[I]).Enabled then
    begin

      if TAction(ActionList1.Actions[I]).ImageIndex >= 0 then
        GetPictureFromImageList(ImageList1, TAction(ActionList1.Actions[I]).ImageIndex, P);

      MakeStudio.AddMenuAction(ActionList1.Actions[I].Name,
        strMenuPath + '\' + TAction(ActionList1.Actions[I]).Category + '\' +
        TAction(ActionList1.Actions[I]).Caption, TAction(ActionList1.Actions[I]).Hint, P,
        IActionCallback(self));
    end;
  end;
//  MakeStudio.AddMenuAction('wizard_actions_break', '-', '', nil, IActionCallback(self));
end;

end.
