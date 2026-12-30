(*-----------------------------------------------------------------------------
The contents of this file are subject to the Mozilla Public License
Version 1.1 (the "License"); you may not use this file except in compliance
with the License. You may obtain a copy of the License at
http://www.mozilla.org/MPL/MPL-1.1.html

Software distributed under the License is distributed on an "AS IS" basis,
WITHOUT WARRANTY OF ANY KIND, either expressed or implied. See the License for
the specific language governing rights and limitations under the License.

The Original Code is: msfrmlogbook.pas

The Initial Developer of the original DMAK-Code is:
  Burkhard Schranz (burkhard.schranz@optimeas.de)
Code move to JEDI VCS:
  Burkhard Schranz (burkhard.schranz@optimeas.de)
  Uwe Schuster (jedivcs@bitcommander.de)

Componentes and used code which is used in this code are explictly stated to
be copyright of the respective author(s).

Last Modified: see History

Known Issues:
-----------------------------------------------------------------------------

Unit history:

2005/26/08  BSchranz  - Created
2005/02/09  BSchranz  - Added Copy, Past, Docking, Debugging
2005/04/09  BSchranz  - Translated to englisch
2005/04/09  USchuster - D5 fix

-----------------------------------------------------------------------------*)

unit msFrmLogbook;

{$I jedi.inc}

interface

uses
  Windows, Messages, SysUtils, Classes, Math, Graphics, Controls, Forms,
  Dialogs, Menus, JvMenus, ImgList, ActnList, StdCtrls, ComCtrls, ExtCtrls,
  JvComponent, JvDockControlForm, msprogram, msglobals,
  JvEmbeddedForms, JvComponentBase, System.Actions, msLanguage;

type
  TFormLogbook = class(TLocalizedForm)
    Panel1: TPanel;
    Splitter1: TSplitter;
    pnMessages: TPanel;
    lvMessages: TListView;
    Panel4: TPanel;
    Logbook: TMemo;
    SaveDialog1: TSaveDialog;
    ActionList1: TActionList;
    acCopyMessages: TAction;
    acSaveLogbook: TAction;
    acNewLogbook: TAction;
    ImageList2: TImageList;
    JvPopupMenu1: TJvPopupMenu;
    mnCopyMessages: TMenuItem;
    JvPopupMenu2: TJvPopupMenu;
    Logbuchleeren1: TMenuItem;
    Logbuchspeichern1: TMenuItem;
    JvDockClient: TJvDockClient;
    Link: TJvEmbeddedFormLink;
    N1: TMenuItem;
    Copyselectedtext1: TMenuItem;
    acCopyTxt: TAction;
    procedure FormCreate(Sender: TObject);
    procedure ToolButton4Click(Sender: TObject);
    procedure ToolButton1Click(Sender: TObject);
    procedure acCopyMessagesExecute(Sender: TObject);
    procedure lvMessagesClick(Sender: TObject);
    procedure lvMessagesData(Sender: TObject; Item: TListItem);
    procedure lvMessagesDblClick(Sender: TObject);
    procedure lvMessagesKeyDown(Sender: TObject; var Key: Word;
      Shift: TShiftState);
    procedure lvMessagesResize(Sender: TObject);
    procedure acCopyTxtExecute(Sender: TObject);
  private
    FImages: TImageList;
    FWasShown: Boolean; // the user can change the width
    procedure LoadImages;
    procedure ShowMessages;
    procedure MessageChanged(AIndex: Integer);
    procedure GoToLogLine(ALine: Integer);
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    procedure AddLogEntry(S: string);
    procedure AddLogEntryStrings(sl: TStrings);
    procedure ClearLogEntrys;
  end;

var
  FormLogbook: TFormLogbook;
  // index in the program
  OnSelectCommand: procedure(AIndex: Integer) = nil;

implementation

{$R *.dfm}

uses
  {$IFDEF DELPHI6_UP}
  DateUtils,
  {$ENDIF DELPHI6_UP}
  ShellAPI, CommCtrl, Clipbrd, msUtils, msSecrets, msMessages;

resourcestring
  stdMessageHandled = '%s (handled)';

procedure FRunMessage(AIndex: Integer);
begin
  FormLogbook.MessageChanged(AIndex);
end;

function FLogLineCount: Integer;
begin
  Result := FormLogbook.Logbook.Lines.Count;
end;

procedure FAddLog(S: string);
begin
  FormLogbook.AddLogEntry(S);
  Forms.Application.ProcessMessages;
end;

procedure FAddLogStrings(sl: TStringList);
begin
  FormLogbook.AddLogEntryStrings(sl);
  Forms.Application.ProcessMessages;
end;

procedure FClearLog;
begin
  FormLogbook.ClearLogEntrys;
  Forms.Application.ProcessMessages;
end;

procedure FSaveLog( Filename:String);
begin
  try
    FormLogbook.Logbook.Lines.SaveToFile( Filename);
  except
    On E:Exception do FAddLog( E.Message);
  end
end;

//:Stores the Logbook with date and time and filename in then Appdata folder
procedure FSaveLogAuto;
var
  S: string;
  Y, M, D, H, min, sec, msec: Word;
begin
  {$IFDEF DELPHI6_UP}
  DecodeDateTime(Now, Y, M, D, H, min, sec, msec);
  {$ELSE}
  DecodeDate(Now, Y, M, D);
  DecodeTime(Now, H, min, sec, msec);
  {$ENDIF DELPHI6_UP}
  if Programhandler.Filename<>'' then
    S := ChangeFileExt(ExtractFileName(Programhandler.Filename), '') + ' ';
  S := S + Format('%d_%d_%d (%d_%d_%d).txt', [Y, M, D, H, min, sec]);
                     
  S := GetJAppDataFolder + S;
  FormLogbook.Logbook.Lines.SaveToFile(S);
end;

constructor TFormLogbook.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  LoadImages;

  //Logbook
  _AddLog := FAddLog;
  _AddLogStrings := FAddLogStrings;
  _ClearLog := FClearLog;
  _SaveLogAuto := FSaveLogAuto;
  _SaveLog := FSaveLog;
  ProgramAddLog := FAddLog;
  ProgramClearLog := FClearLog;
  OnRunMessage := FRunMessage;
  GetLogLineCount := FLogLineCount;
end;

destructor TFormLogbook.Destroy;
begin
  //Logbook
  _AddLog := nil;
  _AddLogStrings := nil;
  _ClearLog := nil;
  _SaveLogAuto := nil;
  _SaveLog := nil;
  ProgramAddLog := nil;
  ProgramClearLog := nil;

  OnRunMessage := nil;
  GetLogLineCount := nil;
  inherited Destroy;
end;

procedure TFormLogbook.AddLogEntryStrings(sl: TStrings);
var
  I: Integer;
begin
  for I := 0 to sl.Count - 1 do
    AddLogEntry(sl[I]);
end;

procedure TFormLogbook.ClearLogEntrys;
begin
  Logbook.Clear;
  // a script can clear the logbook too, its messages are still counted
  if Programhandler.IsRun then
    ForgetLogLines
  else
    ClearRunMessages;
end;

procedure TFormLogbook.AddLogEntry(S: string);
begin
  Logbook.Lines.Add(MaskSecrets(S));
  Logbook.SelStart := Length(Logbook.Text);
end;

// The symbols of Windows, in the order of TRunMessageKind
procedure TFormLogbook.LoadImages;
const
  Icons: array [TRunMessageKind] of SHSTOCKICONID = (SIID_ERROR, SIID_WARNING,
    SIID_INFO);
var
  Id: SHSTOCKICONID;
  Info: SHSTOCKICONINFO;
  Icon: TIcon;
begin
  FImages := TImageList.CreateSize(GetSystemMetrics(SM_CXSMICON),
    GetSystemMetrics(SM_CYSMICON));
  FImages.ColorDepth := cd32Bit;
  // without this call the form would have to free it
  InsertComponent(FImages);
  Icon := TIcon.Create;
  try
    for Id in Icons do
    begin
      FillChar(Info, SizeOf(Info), 0);
      Info.cbSize := SizeOf(Info);
      if Succeeded(SHGetStockIconInfo(Id, SHGSI_ICON or SHGSI_SMALLICON, Info))
      then
      begin
        Icon.Handle := Info.hIcon;
        FImages.AddIcon(Icon);
      end;
    end;
  finally
    Icon.Free;
  end;
  lvMessages.SmallImages := FImages;
end;

procedure TFormLogbook.ShowMessages;
var
  IsAtEnd: Boolean;
  Count: Integer;
begin
  Count := lvMessages.Items.Count;
  IsAtEnd := (lvMessages.Selected = nil) and (RunMessageCount > Count);
  lvMessages.Items.Count := RunMessageCount;
  if pnMessages.Visible <> (RunMessageCount > 0) then
  begin
    if not FWasShown then
      pnMessages.Width := Panel1.ClientWidth div 2;
    FWasShown := True;
    pnMessages.Visible := RunMessageCount > 0;
    Splitter1.Visible := pnMessages.Visible;
    // must be at the left side of the list
    Splitter1.Left := pnMessages.Left - Splitter1.Width;
    // while the list is hidden, its size can be an old one
    if pnMessages.Visible then
      lvMessagesResize(nil);
  end;
  if IsAtEnd then
    lvMessages.Items[RunMessageCount - 1].MakeVisible(False);
end;

procedure TFormLogbook.MessageChanged(AIndex: Integer);
begin
  if AIndex < 0 then
    lvMessages.Selected := nil;
  if (AIndex >= 0) and (AIndex < lvMessages.Items.Count) then
    lvMessages.UpdateItems(AIndex, AIndex)
  else
    ShowMessages;
end;

procedure TFormLogbook.lvMessagesData(Sender: TObject; Item: TListItem);
var
  M: TRunMessage;
begin
  if Item.Index >= RunMessageCount then
    Exit;
  M := RunMessage(Item.Index);
  // Without the folder, so that the text is visible. The log has the full path
  Item.Caption := StringReplace(M.SourceText(False), sLineBreak, ' ', [rfReplaceAll]);
  if M.IsHandled then
    Item.Caption := Format(stdMessageHandled, [Item.Caption]);
  Item.ImageIndex := Ord(M.Kind);
  Item.SubItems.Add(TranslateCaption(M.Command));
  if M.MainLine > 0 then
    Item.SubItems.Add(IntToStr(M.MainLine))
  else
    Item.SubItems.Add('');
end;

procedure TFormLogbook.lvMessagesResize(Sender: TObject);
const
  // of the columns behind the text, as in the form
  Widths: array [1 .. 2] of Integer = (120, 45);
var
  I: Integer;
begin
  // While Windows creates the list, it has no columns yet. Reading the width
  // then sets it to 0
  if not lvMessages.HandleAllocated or
    (Header_GetItemCount(ListView_GetHeader(lvMessages.Handle)) <
    lvMessages.Columns.Count) then
    Exit;
  for I := Low(Widths) to High(Widths) do
    if lvMessages.Columns[I].Width = 0 then
      lvMessages.Columns[I].Width := ScaleValue(Widths[I]);
  lvMessages.Columns[0].Width := Max(ScaleValue(150), lvMessages.ClientWidth -
    lvMessages.Columns[1].Width - lvMessages.Columns[2].Width);
end;

procedure TFormLogbook.GoToLogLine(ALine: Integer);
begin
  if (ALine < 0) or (ALine >= Logbook.Lines.Count) then
    Exit;
  Logbook.SelStart := Logbook.Perform(EM_LINEINDEX, ALine, 0);
  Logbook.SelLength := Length(Logbook.Lines[ALine]);
  Logbook.Perform(EM_SCROLLCARET, 0, 0);
end;

procedure TFormLogbook.lvMessagesClick(Sender: TObject);
begin
  if (lvMessages.ItemIndex >= 0) and (lvMessages.ItemIndex < RunMessageCount)
  then
    GoToLogLine(RunMessage(lvMessages.ItemIndex).LogLine);
end;

// Selects the command. Of an included script it is the "include" command
procedure TFormLogbook.lvMessagesDblClick(Sender: TObject);
var
  Line: Integer;
begin
  lvMessagesClick(Sender);
  if (lvMessages.ItemIndex < 0) or (lvMessages.ItemIndex >= RunMessageCount)
  then
    Exit;
  Line := RunMessage(lvMessages.ItemIndex).MainLine;
  if (Line > 0) and (Line <= Programhandler.Count) and
    not Programhandler.IsRun and Assigned(OnSelectCommand) then
    OnSelectCommand(Line - 1);
end;

procedure TFormLogbook.lvMessagesKeyDown(Sender: TObject; var Key: Word;
  Shift: TShiftState);
begin
  if Key = VK_RETURN then
    lvMessagesDblClick(Sender)
  else if (Key = Ord('C')) and (Shift = [ssCtrl]) then
    acCopyMessages.Execute;
end;

procedure TFormLogbook.acCopyMessagesExecute(Sender: TObject);
var
  Lines: TStringList;
  I: Integer;
begin
  Lines := TStringList.Create;
  try
    for I := 0 to RunMessageCount - 1 do
      Lines.Add(RunMessage(I).SourceText);
    Clipboard.AsText := Lines.Text;
  finally
    Lines.Free;
  end;
end;

procedure TFormLogbook.ToolButton4Click(Sender: TObject);
begin
  ClearLogEntrys;
end;

procedure TFormLogbook.ToolButton1Click(Sender: TObject);
begin
  if SaveDialog1.Execute then
  begin
    Logbook.Lines.SaveToFile(SaveDialog1.FileName);
  end;
end;

procedure TFormLogbook.acCopyTxtExecute(Sender: TObject);
begin
  // Copy selected text
  Logbook.CopyToClipboard;
end;

procedure TFormLogbook.FormCreate(Sender: TObject);
begin
  ImageList2.GetIcon( 32, Icon);
end;

end.
