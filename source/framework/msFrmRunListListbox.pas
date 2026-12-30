(*-----------------------------------------------------------------------------
The contents of this file are subject to the Mozilla Public License
Version 1.1 (the "License"); you may not use this file except in compliance
with the License. You may obtain a copy of the License at
http://www.mozilla.org/MPL/MPL-1.1.html

Software distributed under the License is distributed on an "AS IS" basis,
WITHOUT WARRANTY OF ANY KIND, either expressed or implied. See the License for
the specific language governing rights and limitations under the License.

The Original Code is: msfrmrunlistlistbox.pas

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
2005/09/02  BSchranz  - Added Copy, Past, Docking, Debugging
2005/09/04  BSchranz  - Translated to englisch
2005/09/04  USchuster - D5 fix
2005/09/12  USchuster - another D5 fix and minor style cleaning
2006/02/05  BSchranz  - Include Support Added

-----------------------------------------------------------------------------*)

unit msFrmRunListListbox;

{$I jedi.inc}

interface

uses
  Windows, Messages, SysUtils, Classes, Graphics, Controls, Forms,
  Dialogs, msglobals, JvComponent, JvDragDrop, StdCtrls, ExtCtrls,
  msprogram, JvEmbeddedForms, ImgList, Menus, ActnList, msutils,
  JvComponentBase, msLanguage;

type
  TFormRunlistLisbox = class(TLocalizedForm, IProgramNotification)
    Panel8: TPanel;
    ModuleListBox: TListBox;
    Link: TJvEmbeddedFormLink;
    PopupList: TPopupMenu;
    ImageList1: TImageList;
    mnCopy: TMenuItem;
    mnCut: TMenuItem;
    mnPaste: TMenuItem;
    mnDelete: TMenuItem;
    N1: TMenuItem;
    mnAdd: TMenuItem;
    N2: TMenuItem;
    mnEdit: TMenuItem;
    mnIgnoreErrors: TMenuItem;
    mnWarningsAreErrors: TMenuItem;
    mnSaveResult: TMenuItem;
    mnHelp: TMenuItem;
    ActionList1: TActionList;
    PanelInclude: TPanel;
    Label1: TLabel;
    ImageInclude: TImage;
    procedure FormDestroy(Sender: TObject);
    procedure mnPasteClick(Sender: TObject);
    procedure mnCutClick(Sender: TObject);
    procedure mnCopyClick(Sender: TObject);
    procedure PopupListPopup(Sender: TObject);
    procedure mnDeleteClick(Sender: TObject);
    procedure mnEditClick(Sender: TObject);
    procedure mnIgnoreErrorsClick(Sender: TObject);
    procedure mnWarningsAreErrorsClick(Sender: TObject);
    procedure mnSaveResultClick(Sender: TObject);
    procedure mnHelpClick(Sender: TObject);
    procedure ModuleListBoxClick(Sender: TObject);
    procedure ModuleListBoxDragDrop(Sender, Source: TObject; X, Y: Integer);
    procedure ModuleListBoxDragOver(Sender, Source: TObject; X, Y: Integer;
      State: TDragState; var Accept: Boolean);
    procedure FormCreate(Sender: TObject);
    procedure ModuleListBoxDblClick(Sender: TObject);
    procedure ModuleListBoxMeasureItem(Control: TWinControl;
      Index: Integer; var Height: Integer);
    procedure ModuleListBoxDrawItem(Control: TWinControl; Index: Integer;
      Rect: TRect; State: TOwnerDrawState);
  private
    FFilledCommands: Integer; // number of commands in the menu
    fExecBitmap: TBitmap;
    fExecPosition: Integer;
    // Commands, also of plugins, draw with the size 100 %. Windows enlarges it
    procedure BeginZoom(ACanvas: TCanvas; ATop: Integer);
    procedure EndZoom(ACanvas: TCanvas);
    procedure UseDesignFont(ACanvas: TCanvas);
  protected
    //Start/Stop/Debug
    procedure OnBeforeStartProgram; stdcall;
    procedure OnAfterStopProgram; stdcall;
    procedure OnProgramPaused; stdcall;
    procedure OnSetProgramPosition(const ItemIndex: Integer); stdcall;
    procedure OnSetProgress(const ACaption: string; const ProgressMin, ProgressMax,
    ProgressPosition: Integer); stdcall;

    //List Notifications
    procedure OnClearItems; stdcall;
    procedure OnRefresh; stdcall;
    procedure OnAddItem(const ItemIndex: Integer); stdcall;
    procedure OnInsertItem(const InsertAt: Integer); stdcall;
    procedure OnDeleteItem(const ItemIndex: Integer); stdcall;
    procedure OnItemChanged(const ItemIndex: Integer); stdcall;
    procedure OnExchangeItem(const Index1, Index2: Integer); stdcall;
    procedure OnSelectionChanged(const ItemIndex: Integer); stdcall;

    //for future purpose - not used yet
    procedure OnNotify(const Notification: Integer; const Param: OLEVariant); stdcall;

    procedure AddModule(Sender: TObject);
  public
    // Called again if other commands are visible
    procedure FillMenu;
  end;

var
  FormRunlistLisbox: TFormRunlistLisbox;

implementation

{$R *.dfm}

uses
  System.Types, System.Math, msmain, msErrorHandling, msScriptFormat, msHelpPages;

resourcestring
  stdSaveResult = 'Save result';
  stdSaveResultPrompt = 'Variable for the result (%s). Empty: do not save it';
  stdSaveResultUnknown = 'see the help of the plugin';
  stdErrSaveResultName = '"%s" is not a possible name of a variable';

procedure TFormRunlistLisbox.ModuleListBoxDblClick(Sender: TObject);
begin
  if ModuleListBox.ItemIndex >= 0 then
    Programhandler.Items[ModuleListBox.ItemIndex].Edit;
end;

procedure TFormRunlistLisbox.ModuleListBoxMeasureItem(Control: TWinControl;
  Index: Integer; var Height: Integer);
begin
  UseDesignFont(TListBox(Control).Canvas);
  Height := TCommand(Programhandler.ActiveProgram[Index]).GetDrawHeight(TListBox(Control).Canvas);
  // Windows does not allow more than 255
  Height := Min(255, MulDiv(Height, GetTextSize, 100));
end;

procedure TFormRunlistLisbox.UseDesignFont(ACanvas: TCanvas);
begin
  if GetTextSize <> 100 then
    ACanvas.Font.Height := MulDiv(ModuleListBox.Font.Height, 100, GetTextSize);
end;

procedure TFormRunlistLisbox.BeginZoom(ACanvas: TCanvas; ATop: Integer);
var
  Form: TXForm;
begin
  if GetTextSize = 100 then
    Exit;
  UseDesignFont(ACanvas);
  FillChar(Form, SizeOf(Form), 0);
  Form.eM11 := GetTextSize / 100;
  Form.eM22 := Form.eM11;
  Form.eDy := ATop - ATop * Form.eM22;
  SetGraphicsMode(ACanvas.Handle, GM_ADVANCED);
  SetWorldTransform(ACanvas.Handle, Form);
end;

procedure TFormRunlistLisbox.EndZoom(ACanvas: TCanvas);
var
  Form: TXForm;
begin
  if GetTextSize = 100 then
    Exit;
  FillChar(Form, SizeOf(Form), 0);
  ModifyWorldTransform(ACanvas.Handle, Form, MWT_IDENTITY);
  SetGraphicsMode(ACanvas.Handle, GM_COMPATIBLE);
end;

procedure TFormRunlistLisbox.ModuleListBoxDrawItem(Control: TWinControl;
  Index: Integer; Rect: TRect; State: TOwnerDrawState);
var
  I: Integer;
  aRect: TRect;
begin
  TListBox(Control).Canvas.Brush.Color := clWindow;
  TListBox(Control).Canvas.FillRect(Rect);
  // rounded up: the background is drawn up to the border
  aRect := System.Types.Rect(MulDiv(Rect.Left, 100, GetTextSize), Rect.Top,
    Ceil(Rect.Right * 100 / GetTextSize),
    Rect.Top + Ceil(Rect.Height * 100 / GetTextSize));
  BeginZoom(TListBox(Control).Canvas, Rect.Top);
  try

    //Execution Point
    if Programhandler.IsRun then
    begin
      aRect.Left := aRect.Left + ScalePixel(20);
      if Index = fExecPosition then
        DrawGlyph(TListBox(Control).Canvas, Rect.Left + 2, Rect.Top + 2, fExecBitmap)
    end;

    if Programhandler.IsRun and TCommand(Programhandler.ActiveProgram[Index]).Breakpoint then
      I := 2
    else
    if not(Programhandler.IsRun) and TCommand(Programhandler.ActiveProgram[Index]).Breakpoint then
      I := 1
    else
      I := 0;

    TCommand(Programhandler.ActiveProgram[Index]).Draw(TListBox(Control).Canvas, aRect, State, I);
  finally
    EndZoom(TListBox(Control).Canvas);
  end;

  PanelInclude.Visible := Programhandler.ActiveProgram.IsInclude;
  ImageInclude.Hint := Programhandler.ActiveProgram.Filename;

end;

procedure TFormRunlistLisbox.FormCreate(Sender: TObject);
begin
  fExecPosition := -1;
  fExecBitmap := TBitmap.Create;
  ImageList1.GetBitmap(8, fExecBitmap);
  fExecBitmap.TransparentMode := tmAuto;
  fExecBitmap.Transparent := True;
  ModuleListBox.DoubleBuffered := True;
  FillMenu;
  Programhandler.AddNotification(Self);
end;

procedure TFormRunlistLisbox.ModuleListBoxDragOver(Sender, Source: TObject; X,
  Y: Integer; State: TDragState; var Accept: Boolean);
begin
  Accept := ((Source is TCommandTypeDragObject) and
            (TCommandTypeDragObject(Source).CommandType <> nil)) or
            (Source = ModuleListBox);
end;

procedure TFormRunlistLisbox.ModuleListBoxDragDrop(Sender, Source: TObject; X,
  Y: Integer);
var
  M: TCommand;
  I: Integer;
begin
  if (Source is TCommandTypeDragObject) and
    (TCommandTypeDragObject(Source).CommandType <> nil) then
  begin
    M := Programhandler.CreateCommand(TCommandTypeDragObject(Source)
      .CommandType);
    I := ModuleListBox.ItemAtPos(Point(X, Y), True);
    if M.Edit then
    begin
      if I > -1 then
      begin
        Programhandler.Insert(I, M)
      end
      else
      begin
        Programhandler.Add(M);
        I := Programhandler.Count-1;
      end;
      Programhandler.ClearSelection;
      Programhandler.Selected := Programhandler.Items[I];
      Programhandler.Items[I].Selected := True;
      ModuleListBox.SetFocus;
    end;
  end
end;

procedure TFormRunlistLisbox.OnProgramPaused;
begin

end;

procedure TFormRunlistLisbox.OnExchangeItem(const Index1, Index2: Integer);
begin
  ModuleListBox.Items.Exchange(Index1, Index2);
  Programhandler.Refresh;
end;

procedure TFormRunlistLisbox.OnNotify(const Notification: Integer;
  const Param: OLEVariant);
begin

end;

procedure TFormRunlistLisbox.OnBeforeStartProgram;
begin
  ModuleListBox.Invalidate;
end;

procedure TFormRunlistLisbox.OnSelectionChanged(const ItemIndex: Integer);
begin
  if ModuleListBox.Selected[ItemIndex] <> Programhandler.Items[ItemIndex].Selected then
    ModuleListBox.Selected[ItemIndex] := Programhandler.Items[ItemIndex].Selected;
end;

procedure TFormRunlistLisbox.OnClearItems;
begin
  ModuleListBox.Clear;
end;

procedure TFormRunlistLisbox.OnSetProgramPosition(const ItemIndex: Integer);
var
  S: string;
begin
  fExecPosition := ItemIndex;

  S := ModuleListBox.Items[ModuleListBox.ItemIndex];
  ModuleListBox.Items[ModuleListBox.ItemIndex] := '';
  ModuleListBox.Items[ModuleListBox.ItemIndex] := S;

  ModuleListBox.ItemIndex := ItemIndex;

  S := ModuleListBox.Items[ModuleListBox.ItemIndex];
  ModuleListBox.Items[ModuleListBox.ItemIndex] := '';
  ModuleListBox.Items[ModuleListBox.ItemIndex] := S;
end;

procedure TFormRunlistLisbox.OnDeleteItem(const ItemIndex: Integer);
begin
  ModuleListBox.Items.Delete(ItemIndex);
end;

procedure TFormRunlistLisbox.OnRefresh;
begin
  ModuleListBox.Invalidate;
end;

procedure TFormRunlistLisbox.OnItemChanged(const ItemIndex: Integer);
begin
  if (ItemIndex >= 0) and (ItemIndex < ModuleListBox.Items.Count) then
    ModuleListBox.Items[ItemIndex] := DateTimeToStr(Now)+IntToStr(ItemIndex);
end;

procedure TFormRunlistLisbox.OnAfterStopProgram;
begin
  ModuleListBox.Invalidate;
end;

procedure TFormRunlistLisbox.OnInsertItem(const InsertAt: Integer);
begin
  ModuleListBox.Items.Insert(InsertAt, DateTimeToStr(Now) + IntToStr(InsertAt));
end;

procedure TFormRunlistLisbox.OnAddItem(const ItemIndex: Integer);
begin
  ModuleListBox.Items.Add(DateTimeToStr(Now) + IntToStr(ItemIndex));
end;

procedure TFormRunlistLisbox.OnSetProgress(const ACaption: string;
  const ProgressMin, ProgressMax, ProgressPosition: Integer);
begin

end;

procedure TFormRunlistLisbox.ModuleListBoxClick(Sender: TObject);
var
  I: Integer;
begin
  for I := 0 to ModuleListBox.Items.Count - 1 do
    Programhandler.Items[I].Selected := ModuleListBox.Selected[I];

  Programhandler.Selected := Programhandler[ModuleListBox.ItemIndex];
end;

procedure TFormRunlistLisbox.FillMenu;

  function AddMenuCategory(mn: TMenuItem; ACategory: string): TMenuItem;
  var
    I: Integer;
  begin
    Result := nil;

    for I := 0 to mn.Count - 1 do
    begin
      if SameText(StringReplace(mn.Items[I].Caption, '&', '', [rfReplaceAll]), ACategory) then
      begin
        Result := mn.Items[I];
        Break;
      end;
    end;

    if Result = nil then //not found
    begin
      Result := TMenuItem.Create(ActionList1.Owner);
      Result.Caption := ACategory;
      mn.Insert(0, Result);
    end;
  end;

var
  ac: TAction;
  mn: TMenuItem;
  I: Integer;
begin
  for I := FFilledCommands to CommandTypes.Count-1 do
  begin
    //Add the bitmap to the imagelist of the actionlist
    if not CommandTypes.Items[I].Bitmap.Empty then
    begin
      if (CommandTypes.Items[I].Bitmap.Width = ImageList1.Width) and
         (CommandTypes.Items[I].Bitmap.Height = ImageList1.Height) then
      begin
        ImageList1.AddMasked(CommandTypes.Items[I].Bitmap,
          CommandTypes.Items[I].Bitmap.TransparentColor);
      end;
    end;

    //Add the Moduletype to Actionlist and Menus
    ac := TAction.Create(ActionList1.Owner);
    ac.Caption := CommandTypes.Items[I].Name;
    ac.Name := 'acmod' + IntToStr(ActionList1.ActionCount);
    ac.ImageIndex := ImageList1.Count-1;
    ac.Tag := I;
    ac.OnExecute := AddModule;
    ac.ActionList := ActionList1;

    //PopupList Menu
    mn := TMenuItem.Create(ActionList1.Owner);
    mn.Action := ac;
    AddMenuCategory(mnAdd, CommandTypes.Items[I].Category).Add(mn);
  end;
  FFilledCommands := CommandTypes.Count;
  UpdateCommandMenu(mnAdd);
end;

procedure TFormRunlistLisbox.AddModule(Sender: TObject);
var
  M: TCommand;
begin
  if Sender is TAction then
  begin
    M := Programhandler.CreateCommand(CommandTypes[TAction(Sender).Tag]);
    if M.Edit then
      Programhandler.AddNew(M)
    else
      M.Free;
  end;
end;


procedure TFormRunlistLisbox.mnEditClick(Sender: TObject);
begin
  if Programhandler.Selected <> nil then
    Programhandler.Selected.Edit;
end;

procedure TFormRunlistLisbox.mnDeleteClick(Sender: TObject);
begin
  if Programhandler.SelectedCount > 0 then
    Programhandler.DeleteSelectedItems;
end;

// "if", "try" and so on have no errors which could be ignored
function CanIgnoreErrors(M: TCommand): Boolean;
begin
  Result := (M <> nil) and not Programhandler.IsSystemCommand(M) and
    not SameText(M.Identifier, IDRAISE);
end;

procedure TFormRunlistLisbox.mnIgnoreErrorsClick(Sender: TObject);
var
  I: Integer;
  Value: Boolean;
begin
  if not CanIgnoreErrors(Programhandler.Selected) then
    Exit;

  Value := not Programhandler.Selected.IgnoreExecutionError;
  for I := 0 to Programhandler.Count - 1 do
    if ((Programhandler.Items[I] = Programhandler.Selected) or
      Programhandler.Items[I].Selected) and CanIgnoreErrors(Programhandler.Items[I]) then
      Programhandler.Items[I].IgnoreExecutionError := Value;
  Programhandler.Modified := True;
  Programhandler.Refresh;
end;

procedure TFormRunlistLisbox.mnWarningsAreErrorsClick(Sender: TObject);
var
  I: Integer;
  Value: Boolean;
begin
  if not CanIgnoreErrors(Programhandler.Selected) then
    Exit;

  Value := not Programhandler.Selected.WarningsAreErrors;
  for I := 0 to Programhandler.Count - 1 do
    if ((Programhandler.Items[I] = Programhandler.Selected) or
      Programhandler.Items[I].Selected) and
      CanIgnoreErrors(Programhandler.Items[I]) then
      Programhandler.Items[I].WarningsAreErrors := Value;
  Programhandler.Modified := True;
  Programhandler.Refresh;
end;

// A variable which is already set can always be removed
function CanSaveResult(M: TCommand): Boolean;
var
  IsKnown: Boolean;
begin
  Result := CanIgnoreErrors(M) and ((M.ResultVariable <> '') or
    (Programhandler.GetResultText(M, IsKnown) <> '') or not IsKnown);
end;

procedure TFormRunlistLisbox.mnHelpClick(Sender: TObject);
begin
  if Programhandler.Selected = nil then
    OpenHelp('')
  else
    OpenHelp('command:' + Programhandler.Selected.Identifier);
end;

procedure TFormRunlistLisbox.mnSaveResultClick(Sender: TObject);
var
  M: TCommand;
  Name, Text: string;
  IsKnown: Boolean;
begin
  M := Programhandler.Selected;
  if not CanSaveResult(M) then
    Exit;

  Text := TranslateText(Programhandler.GetResultText(M, IsKnown));
  if Text = '' then
    Text := stdSaveResultUnknown;
  Name := M.ResultVariable;
  repeat
    if not InputQuery(stdSaveResult, Format(stdSaveResultPrompt, [Text]),
      Name) then
      Exit;
    Name := Trim(Name);
    if (Name = '') or IsName(Name) then
      Break;
    MessageDlg(Format(stdErrSaveResultName, [Name]), mtError, [mbOK], 0);
  until False;

  if Name = M.ResultVariable then
    Exit;
  M.ResultVariable := Name;
  Programhandler.Modified := True;
  Programhandler.Refresh;
end;

procedure TFormRunlistLisbox.PopupListPopup(Sender: TObject);
begin
  mnSaveResult.Enabled := CanSaveResult(Programhandler.Selected);
  mnIgnoreErrors.Enabled := CanIgnoreErrors(Programhandler.Selected);
  mnIgnoreErrors.Checked := mnIgnoreErrors.Enabled and
    Programhandler.Selected.IgnoreExecutionError;
  mnWarningsAreErrors.Enabled := mnIgnoreErrors.Enabled;
  mnWarningsAreErrors.Checked := mnWarningsAreErrors.Enabled and
    Programhandler.Selected.WarningsAreErrors;
  mnEdit.Enabled := Programhandler.Selected <> nil;
  mnCopy.Enabled := Programhandler.CanCopy;
  mnCut.Enabled := Programhandler.CanCopy;
  mnPaste.Enabled := Programhandler.CanPaste;
  mnDelete.Enabled := Programhandler.SelectedCount>0;
end;

procedure TFormRunlistLisbox.mnCopyClick(Sender: TObject);
begin
  if Programhandler.CanCopy then
    Programhandler.CopySelectionToClipboard;
end;

procedure TFormRunlistLisbox.mnCutClick(Sender: TObject);
begin
  if Programhandler.CanCopy then
    Programhandler.CutSelectionToClipboard;
end;

procedure TFormRunlistLisbox.mnPasteClick(Sender: TObject);
begin
  if Programhandler.CanPaste then
    Programhandler.PasteFromClipboard;
end;

procedure TFormRunlistLisbox.FormDestroy(Sender: TObject);
begin
  fExecBitmap.Free;
end;

end.
