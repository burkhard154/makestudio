(* -----------------------------------------------------------------------------
  The contents of this file are subject to the Mozilla Public License
  Version 1.1 (the "License"); you may not use this file except in compliance
  with the License. You may obtain a copy of the License at
  http://www.mozilla.org/MPL/MPL-1.1.html

  Software distributed under the License is distributed on an "AS IS" basis,
  WITHOUT WARRANTY OF ANY KIND, either expressed or implied. See the License for
  the specific language governing rights and limitations under the License.

  The Original Code is: main.pas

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

  2003/11/22  BSchranz  - 1st Migrationstep from DMAK code to MakeStudio
  2003/11/28  USchuster - 2nd Migrationstep
  (- changed TActionManager, TActionMainMenuBar and TActionToolBar
  to TActionList, TMainMenu and TToolBar
  - removed unused EventHandlers procedures
  - D5 ListBox fix)
  2003/12/05  USchuster - re-formatted
  - fixed #bf006 (remove last filename from caption on new file)
  - fixed #bf008 (fixed name of logbook in menu)
  - fixed #bf010 (changed makefile filtername and extension)
  - fixed #bf012 (create forms on demand)
  - changed Caption
  - fixed selection of Delphiversion for D5
  2004/02/24  USchuster - Update to JVCL 3.0 / JCL 1.90 (mantis #1353)
  2004/05/01  USchuster - changes according to the latest version of msModuleDataClass.pas
  2005/01/02  BSchranz  - Migration to MakeStudio with external plugins
  2005/02/04  USchuster - preparations for check in
  2005/08/12  BSchranz  - command line version "jmak.exe" added
  2005/08/25  BSchranz  - Docking added, copy, paste..., debugging
  2005/04/09  BSchranz  - Translated to englisch
  2006/02/05  BSchranz  - Include Support Added
  2006/06/07  USchuster - D5 fix
  2006/06/17  USchuster - fix for D9 and lower(removed D10 properties from .dfm)
  - fixed command menu creation(supports sub categories now)

  ----------------------------------------------------------------------------- *)

unit msMain;

{$I jedi.inc}

interface

uses
  Windows, Messages, SysUtils, Classes, Graphics, Controls, Forms, Dialogs,
  ComCtrls, ActnList, StdCtrls, ImgList, ExtCtrls, Menus, ToolWin, msProgram,
  AppEvnts, ShellAPI, JvComponent, JvDragDrop,
  makestudio_TLB, JvExComCtrls, JvProgressBar, Buttons, JvMenus, msVarHandler,
  JvComCtrls, JvDockControlForm, JvDockVIDStyle, JvDockVSNetStyle,
  JvExControls, JvWaitingGradient, JvStatusBar, JvListView, JclFileUtils,
  JvEmbeddedForms, JvDockSupportProc, JvMRUManager, JvAppStorage,
  JvAppRegistryStorage, JvFormPlacement, JvXPCore, JvExExtCtrls, JvControlBar,
  JvDockTree, msHelpPages, JvToolBar, JvComponentBase,
  JclStrings, System.Actions, System.ImageList, msScriptView, msLanguage, msTour;

type
  TDefaultDockProc = procedure of object;

  TFormMain = class(TLocalizedForm, IProgramNotification)
    ImageList1: TImageList;
    OpenDialog: TOpenDialog;
    SaveDialog: TSaveDialog;
    ApplicationEvents1: TApplicationEvents;
    ActionList1: TActionList;
    acAddModule: TAction;
    acDeleteModule: TAction;
    acModuleUp: TAction;
    acModuleDown: TAction;
    acExit: TAction;
    acRun: TAction;
    acOpen: TAction;
    acSave: TAction;
    acNew: TAction;
    acEditModule: TAction;
    acLogbook: TAction;
    acToggleView: TAction;
    acScriptView: TAction;
    mnScriptView: TMenuItem;
    acExpandList: TAction;
    acCollapse: TAction;
    acPrint: TAction;
    acModulePath: TAction;
    acSeparator: TAction;
    acInfo: TAction;
    acBriefView: TAction;
    Datei1: TMenuItem;
    Neu1: TMenuItem;
    ffnen1: TMenuItem;
    Speichern1: TMenuItem;
    Beenden1: TMenuItem;
    mnView: TMenuItem;
    exteditor1: TMenuItem;
    Extra1: TMenuItem;
    Modulverzeichnissebearbeiten1: TMenuItem;
    N8: TMenuItem;
    mnHelp: TMenuItem;
    Info1: TMenuItem;
    PopupNew: TPopupMenu;
    acSchedule: TAction;
    acOpenLogbookFolder: TAction;
    Logbuchordnerffnen1: TMenuItem;
    acStop: TAction;
    acVarhandler: TAction;
    JvMainMenu1: TJvMainMenu;
    acSyntaxCheck: TAction;
    mnRun: TMenuItem;
    Start2: TMenuItem;
    Stopp1: TMenuItem;
    N9: TMenuItem;
    Syntaxberprfung1: TMenuItem;
    acToggleBreakpoint: TAction;
    Haltepunktumschalten1: TMenuItem;
    StatusBar: TJvStatusBar;
    acPasswords: TAction;
    Passwords1: TMenuItem;
    acExtensions: TAction;
    Extensions1: TMenuItem;
    acAIAccess: TAction;
    AIAccess1: TMenuItem;
    mnLanguage: TMenuItem;
    mnTextSize: TMenuItem;
    acAIServices: TAction;
    AIServices1: TMenuItem;
    Schedule1: TMenuItem;
    acCommandList: TAction;
    Bearbeiten1: TMenuItem;
    acCopy: TAction;
    acCut: TAction;
    acPaste: TAction;
    acDeleteSelection: TAction;
    acSelectAll: TAction;
    acDebugNext: TAction;
    Kopieren1: TMenuItem;
    Ausschneiden1: TMenuItem;
    Einfgen1: TMenuItem;
    N11: TMenuItem;
    AllesAuswhlen1: TMenuItem;
    N12: TMenuItem;
    Hinzufgen3: TMenuItem;
    Lschen4: TMenuItem;
    N13: TMenuItem;
    Befehlnachunten1: TMenuItem;
    Befehlnachunten2: TMenuItem;
    Kommandobearbeiten1: TMenuItem;
    N14: TMenuItem;
    N4: TMenuItem;
    NchsteAnweisungausfhren1: TMenuItem;
    JvMRUManager: TJvMRUManager;
    N6: TMenuItem;
    JvFormStorage: TJvFormStorage;
    JvAppRegistryStorage: TJvAppRegistryStorage;
    mnCommands: TMenuItem;
    acSaveAs: TAction;
    N3: TMenuItem;
    Speichern2: TMenuItem;
    acSaveDefaultDesktop: TAction;
    acSaveRunDesktop: TAction;
    acSaveDebugDesktop: TAction;
    JvXPStyleManager1: TJvXPStyleManager;
    acDebugCurrent: TAction;
    Runfromselectedcommand1: TMenuItem;
    JvDragDrop1: TJvDragDrop;
    acHelp: TAction;
    Help1: TMenuItem;
    acTour: TAction;
    Introduction1: TMenuItem;
    JvToolBar1: TJvToolBar;
    ToolButton24: TToolButton;
    ToolButton25: TToolButton;
    ToolButton26: TToolButton;
    ToolButton27: TToolButton;
    ToolButton28: TToolButton;
    ToolButton29: TToolButton;
    ToolButton30: TToolButton;
    ToolButton31: TToolButton;
    ToolButton32: TToolButton;
    ToolButton33: TToolButton;
    ToolButton34: TToolButton;
    ToolButton35: TToolButton;
    ToolButton36: TToolButton;
    ToolButton37: TToolButton;
    ToolButton38: TToolButton;
    ToolButton39: TToolButton;
    ToolButton40: TToolButton;
    ToolButton41: TToolButton;
    ToolButton42: TToolButton;
    ToolButton43: TToolButton;
    ToolButton44: TToolButton;
    ToolButton45: TToolButton;
    ToolButton46: TToolButton;
    Panel1: TPanel;
    PageControl1: TPageControl;
    tabCommands: TTabSheet;
    FormPanelCommands: TJvEmbeddedFormPanel;
    tabVars: TTabSheet;
    FormpanelVars: TJvEmbeddedFormPanel;
    Splitter1: TSplitter;
    Panel2: TPanel;
    Panel3: TPanel;
    PageControl2: TPageControl;
    TabSheet1: TTabSheet;
    FormPanelLogbook: TJvEmbeddedFormPanel;
    Splitter2: TSplitter;
    MainFormPanel: TJvEmbeddedFormPanel;
    acComment: TAction;
    ToolButton1: TToolButton;
    acReplaceScriptDirWithVariable: TAction;
    acReplace: TAction;
    ReplaceDialog: TReplaceDialog;
    ReplacewithActiveScriptDir1: TMenuItem;
    Replace1: TMenuItem;
    N1: TMenuItem;
    procedure acHelpExecute(Sender: TObject);
    procedure acTourExecute(Sender: TObject);
    procedure JvDragDrop1Drop(Sender: TObject; Pos: TPoint; Value: TStrings);
    procedure acDebugCurrentExecute(Sender: TObject);
    procedure acDebugNextExecute(Sender: TObject);
    procedure acSelectAllExecute(Sender: TObject);
    procedure acDeleteSelectionExecute(Sender: TObject);
    procedure acPasteExecute(Sender: TObject);
    procedure acCopyExecute(Sender: TObject);
    procedure acCutExecute(Sender: TObject);
    procedure acSaveAsExecute(Sender: TObject);
    procedure JvMRUManagerClick(Sender: TObject; const RecentName, Caption: string; UserData: Integer);
    procedure acCommandListExecute(Sender: TObject);
    procedure acStopExecute(Sender: TObject);
    procedure ToolButton2Click(Sender: TObject);
    procedure acAddModuleExecute(Sender: TObject);
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure acDeleteModuleExecute(Sender: TObject);
    procedure acEditModuleExecute(Sender: TObject);
    procedure acOpenExecute(Sender: TObject);
    procedure acSaveExecute(Sender: TObject);
    procedure acExitExecute(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure acLogbookExecute(Sender: TObject);
    procedure acRunExecute(Sender: TObject);
    procedure acToggleViewExecute(Sender: TObject);
    procedure acScriptViewExecute(Sender: TObject);
    procedure acNewExecute(Sender: TObject);
    procedure acEditDirsExecute(Sender: TObject);
    procedure acModuleUpExecute(Sender: TObject);
    procedure acModuleDownExecute(Sender: TObject);
    procedure ApplicationEvents1Hint(Sender: TObject);
    procedure acInfoExecute(Sender: TObject);
    procedure acBriefViewExecute(Sender: TObject);
    procedure FormCloseQuery(Sender: TObject; var CanClose: Boolean);
    procedure acScheduleExecute(Sender: TObject);
    procedure acOpenLogbookFolderExecute(Sender: TObject);
    procedure acVarhandlerExecute(Sender: TObject);
    procedure acSyntaxCheckExecute(Sender: TObject);
    procedure acToggleBreakpointExecute(Sender: TObject);
    procedure acPasswordsExecute(Sender: TObject);
    procedure acExtensionsExecute(Sender: TObject);
    procedure acAIAccessExecute(Sender: TObject);
    procedure acAIServicesExecute(Sender: TObject);
    procedure acCommentExecute(Sender: TObject);
    procedure acReplaceExecute(Sender: TObject);
    procedure acReplaceScriptDirWithVariableExecute(Sender: TObject);
    procedure ReplaceDialogReplace(Sender: TObject);
  private
    FFilledCommands: Integer; // number of commands in the menus
    FScriptView: TScriptView;
    FScriptSplitter: TSplitter;
    FScriptViewPercent: Integer;
    FTour: TFormTour;
    FTourSplitter: TSplitter;
    procedure ShowTour;
    procedure TourAction(AAction: TTourAction; const AFilename: string);
    procedure TourHide(Sender: TObject);
    procedure FillLanguages;
    procedure UseWindowFile;
    procedure ScriptSplitterMoved(Sender: TObject);
    procedure Panel2Resize(Sender: TObject);
    procedure LanguageClick(Sender: TObject);
    procedure FillTextSizes;
    procedure TextSizeClick(Sender: TObject);
    procedure CreateScriptView;
    procedure ShowScriptView(AVisible: Boolean);
    procedure ScriptViewSelectCommand(Sender: TObject; AIndex: Integer);
    function CheckOpenModified: Boolean;
    function LoadProgram(const AFilename: string): Boolean;
    function ExecuteSaveDialog: Boolean;
    procedure StartProgram(AStartIndex: Integer; AHalt: Boolean);
  protected

    // Docking
    procedure SetMainformPanel;
    procedure ReleaseMainformPanel;

    procedure FillMenus;
    procedure UpdateExtensions;

    procedure OnBeforeStartProgram; stdcall;
    procedure OnAfterStopProgram; stdcall;
    procedure OnProgramPaused; stdcall;
    procedure OnSetProgramPosition(const ItemIndex: Integer); stdcall;
    procedure OnSetProgress(const ACaption: string; const ProgressMin, ProgressMax, ProgressPosition: Integer); stdcall;
    procedure OnClearItems; stdcall;
    procedure OnRefresh; stdcall;
    procedure OnAddItem(const ItemIndex: Integer); stdcall;
    procedure OnInsertItem(const InsertAt: Integer); stdcall;
    procedure OnDeleteItem(const ItemIndex: Integer); stdcall;
    procedure OnItemChanged(const ItemIndex: Integer); stdcall;
    procedure OnExchangeItem(const Index1, Index2: Integer); stdcall;
    procedure OnSelectionChanged(const ItemIndex: Integer); stdcall;

    // for future purpose - not used yet
    procedure OnNotify(const Notification: Integer; const Param: OLEVariant); stdcall;

    procedure UpdateActionList;
  public
    procedure UpdateCaption;

    procedure OnCreateNewModule(Sender: TObject); // Action for Module creation
  end;

var
  FormMain: TFormMain;

// Shows only the visible commands in AMenu, Tag of the actions is their index.
// Returns False if there are none
function UpdateCommandMenu(AMenu: TMenuItem): Boolean;

implementation

uses
{$IFDEF DELPHI6_UP}
  DateUtils,
{$ENDIF DELPHI6_UP}
  msRunListEdit, msEditDirectories,
  msInfo, msGlobals, msResources,
  msUtils, msVarListInspect,
  msfrmLogbook, msfrmCommands, msfrmRunListListbox, Contnrs,
  msFrmSelectCommandTypeByExt, msScriptFormat, msAskInputs, msStoreSecret,
  msSecretList, msExtensionList, msApprovalList, msScheduleList, msAiServiceList,
  msLanguageSettings, msNewExtension, msStorage, JvAppIniStorage,
  System.Math;

resourcestring
  stdMainReplaceDir = 'Do you want to replace "%s" with the placeholder ' +
    '%%%s%%?';
  stdMainSaveFirst = 'Please save the script first!';
  stdMainWindowsLanguage = 'As in Windows';
  stdMainTextSize = '%d %%';
  stdMainTextSizeDefault = '%d %% (default)';
  stdMainTextSizeRestart = 'The text size is used after the next start of ' +
    'Make Studio.';
  stdMainLanguageRestart = 'The language is used after the next start of ' +
    'Make Studio.';

const
  // stored settings
  ScriptViewVisible = 'FormMain\ScriptViewVisible';
  ScriptViewWidth = 'FormMain\ScriptViewWidth'; // percent

{$R *.dfm}

procedure TFormMain.ToolButton2Click(Sender: TObject);
begin
  Close;
end;

procedure TFormMain.acAddModuleExecute(Sender: TObject);
begin
  PopupNew.Popup(Mouse.CursorPos.X, Mouse.CursorPos.Y);
end;

// A message of the logbook was double-clicked
procedure SelectMessageCommand(AIndex: Integer);
begin
  FormMain.ScriptViewSelectCommand(nil, AIndex);
end;

// From a stick: the position of the window and the last files are in a file too
procedure TFormMain.UseWindowFile;
var
  Storage: TJvAppIniFileStorage;
begin
  Storage := TJvAppIniFileStorage.Create(Self);
  Storage.Location := flCustom;
  Storage.FileName := UserFolder + 'window.ini';
  // a stick can be write-protected
  Storage.FlushOnDestroy := CanWriteTo(UserFolder);
  JvFormStorage.AppStorage := Storage;
end;

procedure TFormMain.FormCreate(Sender: TObject);
begin
{$IFDEF DELPHI10_UP}
  JvToolBar1.DrawingStyle := ComCtrls.dsGradient;
{$ENDIF DELPHI10_UP}
  JvAppRegistryStorage.Root := GetMakeStudioBaseRegistryKey;
  if IsPortable then
    UseWindowFile;
  Actionhandler.ActionList := ActionList1;
  Actionhandler.PluginMenu := Extra1;
  Caption := stCaption;
  FillLanguages;
  FillTextSizes;
  // the pictures keep their size, in larger buttons they are at the top
  JvToolBar1.ButtonWidth := MulDiv(JvToolBar1.ButtonWidth, 100, GetTextSize);
  JvToolBar1.ButtonHeight := MulDiv(JvToolBar1.ButtonHeight, 100, GetTextSize);

  OpenDialog.Filter := rsOpenFileFilter;
  OpenDialog.DefaultExt := Copy(ProgramDefaultExt, 2);
  SaveDialog.Filter := rsSaveFileFilter;

  acModuleUp.ShortCut := ShortCut(VK_UP, [ssCtrl]);
  acModuleDown.ShortCut := ShortCut(VK_DOWN, [ssCtrl]);
  acBriefView.Checked := True;

  // Add Notification to Programhandler
  Programhandler.AddNotification(Self);

  // Create Logbook
  FormLogbook := TFormLogbook.Create(Application);
  OnSelectCommand := SelectMessageCommand;

  // Load Plugins
  InitializeApplication;

  // Create all other Forms
  FormCommands := TFormCommands.Create(Application);
  FormVarlistInspect := TFormVarlistInspect.Create(Application);
  FormRunlistLisbox := TFormRunlistLisbox.Create(Application);
  CreateScriptView;

  // Fill Menu tree with commands
  FillMenus;

  UpdateActionList;
end;

procedure TFormMain.CreateScriptView;
begin
  FScriptView := TScriptView.Create(Self);
  FScriptView.Visible := False;
  FScriptView.Parent := Panel2;
  FScriptView.Align := alRight;
  FScriptView.OnSelectCommand := ScriptViewSelectCommand;

  FScriptSplitter := TSplitter.Create(Self);
  FScriptSplitter.Visible := False;
  FScriptSplitter.Parent := Panel2;
  FScriptSplitter.Align := alRight;
  FScriptSplitter.Width := Splitter1.Width;
  FScriptSplitter.MinSize := Splitter1.MinSize;
  FScriptSplitter.ResizeStyle := rsUpdate;
  FScriptSplitter.OnMoved := ScriptSplitterMoved;
  FScriptViewPercent := 50;
  Panel2.OnResize := Panel2Resize;

  Programhandler.AddNotification(FScriptView);
end;

procedure TFormMain.ShowScriptView(AVisible: Boolean);
begin
  acScriptView.Checked := AVisible;
  if AVisible then
  begin
    FScriptView.Visible := True;
    // the splitter must be at the left side of the text
    FScriptSplitter.Left := FScriptView.Left - 1;
  end;
  FScriptSplitter.Visible := AVisible;
  FScriptView.Visible := AVisible;
end;

procedure TFormMain.acScriptViewExecute(Sender: TObject);
begin
  ShowScriptView(not acScriptView.Checked);
end;

// The cursor in the text was moved to another command
procedure TFormMain.ScriptViewSelectCommand(Sender: TObject; AIndex: Integer);
begin
  Programhandler.ClearSelection;
  Programhandler.Selected := Programhandler.Items[AIndex];
  FormRunlistLisbox.ModuleListBox.ItemIndex := AIndex; // makes it visible
  Programhandler.Items[AIndex].Selected := True;
  UpdateActionList;
end;

procedure TFormMain.FormDestroy(Sender: TObject);
begin
  JvFormStorage.AppStorage.WriteBoolean(ScriptViewVisible, acScriptView.Checked);
  JvFormStorage.AppStorage.WriteInteger(ScriptViewWidth, FScriptViewPercent);
end;

procedure TFormMain.ScriptSplitterMoved(Sender: TObject);
begin
  if Panel2.ClientWidth > 0 then
    FScriptViewPercent := EnsureRange(MulDiv(FScriptView.Width, 100,
      Panel2.ClientWidth), 10, 90);
end;

// Otherwise the text covers the list if the window gets smaller
procedure TFormMain.Panel2Resize(Sender: TObject);
begin
  FScriptView.Width := MulDiv(Panel2.ClientWidth, FScriptViewPercent, 100);
end;

procedure TFormMain.acDeleteModuleExecute(Sender: TObject);
var
  I: TCommand;
begin
  if Programhandler.SelectedCount = 0 then
    Exit;

  I := Programhandler.Selected;
  Programhandler.DeleteSelectedItems;

  if Programhandler.Count > 0 then
  begin
    if Programhandler.IndexOf(I) < Programhandler.Count then
      Programhandler.Selected := I
    else
      Programhandler.Selected := Programhandler[Programhandler.Count - 1];
  end;

  Programhandler.Modified := True;
  UpdateCaption;
end;

procedure TFormMain.acEditModuleExecute(Sender: TObject);
begin
  if Programhandler.Selected <> nil then
    Programhandler.Selected.Edit;
end;

function TFormMain.LoadProgram(const AFilename: string): Boolean;
var
  Created: string;
begin
  Result := Programhandler.LoadFromFile(AFilename);
  // a script can need several plugins
  while not Result and (Programhandler.MissingExtension <> '') do
  begin
    if (MessageDlg(AFilename + sLineBreak + sLineBreak +
      Programhandler.LoadError + sLineBreak + sLineBreak + stdSearchExtension,
      mtError, [mbYes, mbNo], 0) <> mrYes) or
      not DlgExtensionList(Programhandler.MissingExtension, Created) then
      Exit;
    UpdateExtensions;
    Result := Programhandler.LoadFromFile(AFilename);
  end;
  if not Result then
    MessageDlg(AFilename + sLineBreak + sLineBreak + Programhandler.LoadError,
      mtError, [mbOK], 0);
end;

// The format of the file depends on the extension
function TFormMain.ExecuteSaveDialog: Boolean;
var
  Extension: string;
begin
  Extension := ProgramDefaultExt;
  SaveDialog.FilterIndex := 1;
  if IsScriptFilename(SaveDialog.Filename) then
  begin
    Extension := ScriptFileExt;
    SaveDialog.FilterIndex := 2;
  end;
  // Windows changes it if another type is selected in the dialog
  SaveDialog.DefaultExt := Copy(Extension, 2);
  Result := SaveDialog.Execute;
end;

procedure TFormMain.acOpenExecute(Sender: TObject);
begin
  if CheckOpenModified then
    if OpenDialog.Execute then
    begin
      if LoadProgram(OpenDialog.Filename) then
        JvMRUManager.Add(OpenDialog.Filename, 0);
    end;
end;

procedure TFormMain.acSaveExecute(Sender: TObject);
begin
  if (Programhandler.Filename <> '') and FileExists(Programhandler.Filename) then
    Programhandler.SaveToFile(Programhandler.Filename)
  else
    acSaveAsExecute(Sender);
end;

procedure TFormMain.acExitExecute(Sender: TObject);
begin
  Close;
end;

procedure TFormMain.FormShow(Sender: TObject);
begin
  SetMainformPanel;

  // the size of the window is known now
  FScriptViewPercent := EnsureRange(JvFormStorage.AppStorage.ReadInteger
    (ScriptViewWidth, 50), 10, 90);
  Panel2Resize(nil);
  ShowScriptView(JvFormStorage.AppStorage.ReadBoolean(ScriptViewVisible, True));

  // command line
  if ParamCount > 0 then
  begin
    // no dialog if the program was started without a user
    if not FindCmdLineSwitch('r', ['-', '/'], True) then
      LoadProgram(ParamStr(1))
    else if Programhandler.LoadFromFile(ParamStr(1)) then
    begin
      Programhandler.Execute;
      if FindCmdLineSwitch('e', ['-', '/'], True) then
        Forms.Application.Terminate;
    end;
  end
  else if not WasTourShown then
    ShowTour;
end;

procedure TFormMain.acLogbookExecute(Sender: TObject);
begin
  ShowDockForm(FormLogbook);
end;

// Asks for the inputs and missing passwords and starts the program
procedure TFormMain.StartProgram(AStartIndex: Integer; AHalt: Boolean);
begin
  if not AskInputs(Programhandler) then
    Exit;
  Programhandler.ReplaceInputVars := True;
  try
    if not AskMissingSecrets(Programhandler) then
      Exit;
    // for programs which are started by this one
    OnSecretMissing := DlgMissingSecret;
    if AHalt then
      Programhandler.HaltOnNextCommand := True;
    Programhandler.Execute(AStartIndex);
  finally
    OnSecretMissing := nil;
    // other starts must not use these values
    Programhandler.InputValues.Clear;
    Programhandler.ReplaceInputVars := False;
  end;
end;

procedure TFormMain.acRunExecute(Sender: TObject);
begin
  if not Programhandler.IsRun then
    StartProgram(0, False)
  else
    Programhandler.IsPaused := False;
end;

procedure TFormMain.acToggleViewExecute(Sender: TObject);
begin
  FormMemo := TFormMemo.Create(Forms.Application); // unit msRunListEdit
  try
    FormMemo.Memo.Lines.Clear;
    FormMemo.Memo.ScrollBars := ssBoth;
    Programhandler.SaveToStrings(FormMemo.Memo.Lines);
    if FormMemo.ShowModal = mrOk then
    begin
      Programhandler.LoadFromStrings(FormMemo.Memo.Lines);
    end;
  finally
    FormMemo.Free;
  end;
end;

procedure TFormMain.acNewExecute(Sender: TObject);
var
  CanClose: Boolean;
begin
  CanClose := True;
  if Programhandler.Modified then
  begin
    case MessageDlg(stCloseQuery, mtConfirmation, [mbYes, mbNo, mbCancel], 0) of
      mrYes:
        begin
          if Programhandler.Filename <> '' then
            Programhandler.SaveToFile(Programhandler.Filename)
          else if ExecuteSaveDialog then
          begin
            Programhandler.SaveToFile(SaveDialog.Filename);
          end
          else
            CanClose := False;
        end;
      mrNo:
        CanClose := True;
      mrCancel:
        CanClose := False;
    end;
  end
  else
    CanClose := True;

  if CanClose then
  begin
    Programhandler.New;
    ForgetUnsavedInputs;
  end;
end;

procedure TFormMain.acEditDirsExecute(Sender: TObject);
begin
  FormEditDirectories := TFormEditDirectories.Create(Forms.Application);
  // unit msEditDirectories
  try
    FormEditDirectories.FillDirList;
    if FormEditDirectories.ShowModal = mrOk then
    begin
      Programhandler.Refresh;
    end;
  finally
    FormEditDirectories.Free;
  end;
end;

procedure TFormMain.acModuleUpExecute(Sender: TObject);
var
  i1, i2: Integer;
begin
  if Programhandler.Selected <> nil then
  begin
    i1 := Programhandler.IndexOf(Programhandler.Selected);
    if i1 > 0 then
    begin
      i2 := i1 - 1;
      Programhandler.Exchange(i1, i2);
    end;
  end;
end;

procedure TFormMain.acModuleDownExecute(Sender: TObject);
var
  i1, i2: Integer;
begin
  if Programhandler.Selected <> nil then
  begin
    i1 := Programhandler.IndexOf(Programhandler.Selected);
    if i1 < Programhandler.Count - 1 then
    begin
      i2 := i1 + 1;
      Programhandler.Exchange(i1, i2);
    end;
  end;
end;

procedure TFormMain.ApplicationEvents1Hint(Sender: TObject);
begin
  StatusBar.Panels[1].Text := Forms.Application.Hint;
end;

procedure TFormMain.acInfoExecute(Sender: TObject);
begin
  AboutBox := TAboutBox.Create(Forms.Application); // unit msInfo
  try
    AboutBox.ShowModal;
  finally
    AboutBox.Free;
  end;
end;

procedure TFormMain.acBriefViewExecute(Sender: TObject);
begin
  acBriefView.Checked := not acBriefView.Checked;
  Programhandler.BriefView := not acBriefView.Checked;
  Programhandler.Refresh;
end;

procedure TFormMain.UpdateCaption;
begin
  Caption := stCaption + ' [' + Programhandler.Filename + ']';
  if Programhandler.Modified then
    Caption := Caption + '*';
  UpdateExtensions;
  UpdateActionList;
end;

procedure TFormMain.FormCloseQuery(Sender: TObject; var CanClose: Boolean);
begin
  CanClose := True;
  if Programhandler.Modified then
  begin
    case MessageDlg(stCloseQuery, mtConfirmation, [mbYes, mbNo, mbCancel], 0) of
      mrYes:
        begin
          if Programhandler.Filename <> '' then
            Programhandler.SaveToFile(Programhandler.Filename)
          else if ExecuteSaveDialog then
          begin
            Programhandler.SaveToFile(SaveDialog.Filename);
          end
          else
            CanClose := False;
        end;
      mrNo:
        CanClose := True;
      mrCancel:
        CanClose := False;
    end;
  end;
end;

procedure TFormMain.OnCreateNewModule(Sender: TObject);
var
  M: TCommand;
begin
  if Sender is TAction then
  begin
    M := Programhandler.CreateCommand(CommandTypes[TAction(Sender).Tag]);
    if M.Edit then
    begin
      Programhandler.AddNew(M);
      UpdateCaption;
    end
    else
      M.Free;
  end;
end;

function TFormMain.CheckOpenModified: Boolean;
begin
  Result := True;
  if Programhandler.Modified then
  begin
    case MessageDlg(stCloseQuery, mtConfirmation, [mbYes, mbNo, mbCancel], 0) of
      mrYes:
        begin
          if Programhandler.Filename <> '' then
            Programhandler.SaveToFile(Programhandler.Filename)
          else if ExecuteSaveDialog then
          begin
            Programhandler.SaveToFile(SaveDialog.Filename);
          end
          else
            Result := False;
        end;
      mrNo:
        Result := True;
      mrCancel:
        Result := False;
    end;
  end;
end;

procedure TFormMain.acScheduleExecute(Sender: TObject);
begin
  DlgScheduleList(Programhandler.Filename, CheckOpenModified);
  UpdateCaption; // the program can be saved now
end;

procedure TFormMain.acOpenLogbookFolderExecute(Sender: TObject);
begin
  ShellExecute(0, 'open', PChar(GetJAppDataFolder), '', PChar(GetJAppDataFolder), SW_SHOW);
end;

procedure TFormMain.acStopExecute(Sender: TObject);
begin
  Programhandler.ActiveProgram.Canceled := True;
end;

procedure TFormMain.acVarhandlerExecute(Sender: TObject);
begin
  ShowDockForm(FormVarlistInspect);
end;

procedure TFormMain.acSyntaxCheckExecute(Sender: TObject);
begin
  if Programhandler.CheckSyntax then
    MessageDlg(stdSyntaxOK, mtInformation, [mbOK], 0);
end;

procedure TFormMain.acToggleBreakpointExecute(Sender: TObject);
begin
  if Programhandler.SelectedCount > 0 then
  begin
    Programhandler.Selected.Breakpoint := not Programhandler.Selected.Breakpoint;

    if not Programhandler.ShowLines and Programhandler.Selected.Breakpoint then
      Programhandler.ShowLines := True;
  end;
end;

procedure TFormMain.acPasswordsExecute(Sender: TObject);
begin
  DlgSecretList;
end;

procedure TFormMain.acAIAccessExecute(Sender: TObject);
begin
  DlgApprovalList;
end;

procedure TFormMain.acAIServicesExecute(Sender: TObject);
begin
  DlgAiServiceList;
end;

// Each language is shown by its own name
procedure TFormMain.FillLanguages;

  procedure AddItem(const ACaption, ALanguage: string);
  var
    Item: TMenuItem;
  begin
    Item := TMenuItem.Create(Self);
    Item.Caption := ACaption;
    Item.Hint := ALanguage;
    Item.RadioItem := True;
    Item.Checked := SameText(ALanguage, GetSelectedLanguage);
    Item.OnClick := LanguageClick;
    mnLanguage.Add(Item);
  end;

var
  Language: string;
begin
  AddItem(stdMainWindowsLanguage, '');
  for Language in GetAvailableLanguages do
    AddItem(GetLanguageName(Language), Language);
end;

procedure TFormMain.LanguageClick(Sender: TObject);
begin
  if TMenuItem(Sender).Checked then
    Exit;
  SetSelectedLanguage(TMenuItem(Sender).Hint);
  TMenuItem(Sender).Checked := True;
  MessageDlg(stdMainLanguageRestart, mtInformation, [mbOK], 0);
end;

procedure TFormMain.FillTextSizes;
var
  Item: TMenuItem;
  Size: Integer;
begin
  for Size in TextSizes do
  begin
    Item := TMenuItem.Create(Self);
    if Size = DefaultTextSize then
      Item.Caption := Format(stdMainTextSizeDefault, [Size])
    else
      Item.Caption := Format(stdMainTextSize, [Size]);
    Item.Tag := Size;
    Item.RadioItem := True;
    Item.Checked := Size = GetSelectedTextSize;
    Item.OnClick := TextSizeClick;
    mnTextSize.Add(Item);
  end;
end;

procedure TFormMain.TextSizeClick(Sender: TObject);
begin
  if TMenuItem(Sender).Checked then
    Exit;
  SetSelectedTextSize(TMenuItem(Sender).Tag);
  TMenuItem(Sender).Checked := True;
  MessageDlg(stdMainTextSizeRestart, mtInformation, [mbOK], 0);
end;

procedure TFormMain.acExtensionsExecute(Sender: TObject);
var
  Created: string;
begin
  if DlgExtensionList('', Created) then
  begin
    UpdateExtensions;
    Programhandler.CreateUnknownCommands;
    // the description of a command can have changed
    Programhandler.Refresh;
    UpdateCaption;
  end;
  if Created <> '' then
  begin
    if FTour <> nil then
      FTour.ExtensionCreated(Created);
    // the test shows how the new command is used
    if CheckOpenModified and LoadProgram(ExtensionTestFile(Created)) then
      JvMRUManager.Add(ExtensionTestFile(Created), 0);
  end;
end;

procedure TFormMain.acCommandListExecute(Sender: TObject);
begin
  ShowDockForm(FormCommands);
end;

procedure TFormMain.acCommentExecute(Sender: TObject);
var
  I: Integer;
begin
  if Programhandler.SelectedCount > 0 then
  begin
    for I := 0 to Programhandler.Count - 1 do
      if Programhandler.Items[I].Selected then
        Programhandler.Items[I].IsIgnored := not Programhandler.Items[I].IsIgnored;
    Programhandler.Refresh;
  end;
end;

procedure TFormMain.ReleaseMainformPanel;
begin
  FormRunlistLisbox.Visible := False;
  FormLogbook.Visible := False;
  FormCommands.Visible := False;
  FormVarlistInspect.Visible := False;
  MainFormPanel.FormLink := nil;
  FormPanelLogbook.FormLink := nil;
  FormPanelCommands.FormLink := nil;
  FormpanelVars.FormLink := nil;
  Refresh;
end;

procedure TFormMain.SetMainformPanel;
begin
  MainFormPanel.FormLink := FormRunlistLisbox.Link;
  FormPanelLogbook.FormLink := FormLogbook.Link;
  FormPanelCommands.FormLink := FormCommands.Link;
  FormCommands.lvModules.Align := alLeft;
  FormPanelCommands.Align := alTop;
  FormPanelCommands.Align := alClient;
  FormCommands.lvModules.Align := alClient;
  FormpanelVars.FormLink := FormVarlistInspect.Link;
  Refresh;
end;

function UpdateCommandMenu(AMenu: TMenuItem): Boolean;
var
  I: Integer;
  Item: TMenuItem;
begin
  Result := False;
  for I := 0 to AMenu.Count - 1 do
  begin
    Item := AMenu[I];
    if Item.Count > 0 then
      Item.Visible := UpdateCommandMenu(Item)
    else if Item.Action <> nil then
      TAction(Item.Action).Visible :=
        CommandTypes[Item.Action.Tag].IsVisible;
    Result := Result or Item.Visible;
  end;
end;

procedure TFormMain.FillMenus;

  function AddMenuCategory(mn: TMenuItem; ACategory: string): TMenuItem;
  var
    I: Integer;
    sl: TStringList;
    S: string;
  begin
    Result := nil;

    sl := TStringList.Create;
    try
      StrTokenToStrings(ACategory, '\', sl);
      if sl.Count > 0 then
      begin
        for I := 0 to mn.Count - 1 do
        begin
          if SameText(StringReplace(mn.Items[I].Caption, '&', '', [rfReplaceAll]), sl[0]) then
          begin
            Result := mn.Items[I];
            Break;
          end;
        end;
      end;

      if Result = nil then // not found
      begin
        Result := TMenuItem.Create(ActionList1.Owner);
        Result.Caption := sl[0];
        mn.Insert(0, Result);
      end;

      if sl.Count > 1 then
      begin
        S := '';
        for I := 1 to sl.Count - 1 do
        begin
          S := S + sl[I];
          if I < sl.Count - 1 then
            S := S + '\';
        end;
        Result := AddMenuCategory(Result, S);
      end;
    finally
      sl.Free;
    end;
  end;

var
  ac: TAction;
  mn: TMenuItem;
  I: Integer;
begin
  // called again if there are new commands
  for I := FFilledCommands to CommandTypes.Count - 1 do
  begin
    if not CommandTypes.Items[I].Bitmap.Empty then
    begin
      if (CommandTypes.Items[I].Bitmap.Width = ImageList1.Width) and (CommandTypes.Items[I].Bitmap.Height = ImageList1.Height) then
      begin
        CommandTypes.Items[I].Bitmap.PixelFormat := pf8bit;
        ImageList1.AddMasked(CommandTypes.Items[I].Bitmap, CommandTypes.Items[I].Bitmap.TransparentColor);
      end;
    end;

    // Add the Moduletype to Actionlist and Menus
    ac := TAction.Create(ActionList1.Owner);
    ac.Caption := CommandTypes.Items[I].Name;
    ac.Name := 'acmod' + IntToStr(ActionList1.ActionCount);
    ac.ImageIndex := ImageList1.Count - 1;
    ac.Tag := I;
    ac.OnExecute := OnCreateNewModule;
    ac.ActionList := ActionList1;

    // MainMenu
    mn := TMenuItem.Create(ActionList1.Owner);
    mn.Action := ac;
    AddMenuCategory(mnCommands, CommandTypes.Items[I].Category).Add(mn);

    // PopupNew Menu
    mn := TMenuItem.Create(ActionList1.Owner);
    mn.Action := ac;
    AddMenuCategory(PopupNew.Items, CommandTypes.Items[I].Category).Add(mn);

    { //PopupList Menu
      mn := TMenuItem.Create(ActionList1.Owner);
      mn.Action := ac;
      AddMenuCategory(PopupContext.Items, CommandTypes.Items[I].Category).Add(mn); }
  end;
  FFilledCommands := CommandTypes.Count;
  UpdateCommandMenu(mnCommands);
  UpdateCommandMenu(PopupNew.Items);
end;

// Shows the commands of the plugins which are used by the program
procedure TFormMain.UpdateExtensions;
begin
  if Programhandler.ActiveProgram.IsRun or
    not CommandTypes.ShowExtensions(Programhandler.GetUsedExtensions) then
    Exit;
  FillMenus;
  if FormCommands <> nil then
    FormCommands.FillCommandList;
  if FormRunlistLisbox <> nil then
    FormRunlistLisbox.FillMenu;
end;

procedure TFormMain.OnProgramPaused;
begin
  UpdateActionList;
end;

procedure TFormMain.OnExchangeItem(const Index1, Index2: Integer);
begin
  UpdateCaption;
end;

procedure TFormMain.OnNotify(const Notification: Integer; const Param: OLEVariant);
begin
  UpdateCaption;
end;

procedure TFormMain.OnBeforeStartProgram;
var
  I: Integer;
  debug: Boolean;
begin
  // Disable everything

  for I := 0 to ActionList1.ActionCount - 1 do
    TAction(ActionList1.Actions[I]).Enabled := False;

  UpdateActionList;

  // debugging or not?
  debug := False;
  debug := Programhandler.HaltOnNextCommand;
  if not debug then
    for I := 0 to Programhandler.Count - 1 do
      debug := debug or Programhandler.Items[I].Breakpoint;

  Forms.Application.ProcessMessages;
end;

procedure TFormMain.OnSelectionChanged(const ItemIndex: Integer);
begin
  UpdateActionList;
end;

procedure TFormMain.OnClearItems;
begin
  UpdateCaption;
end;

procedure TFormMain.OnSetProgramPosition(const ItemIndex: Integer);
begin
end;

procedure TFormMain.OnDeleteItem(const ItemIndex: Integer);
begin
  UpdateCaption;
end;

procedure TFormMain.OnItemChanged(const ItemIndex: Integer);
begin
  UpdateCaption;
end;

procedure TFormMain.OnAfterStopProgram;
var
  I: Integer;
begin
  SaveLogAuto;

  // enable evereything again
  for I := 0 to ActionList1.ActionCount - 1 do
    TAction(ActionList1.Actions[I]).Enabled := True;

  UpdateActionList;
  acModulePath.Enabled := False; // !!! does not work yet

  if FTour <> nil then
    FTour.ProgramFinished(Programhandler.Filename,
      not Programhandler.LastError.IsEmpty);

  Forms.Application.ProcessMessages;
end;

procedure TFormMain.OnInsertItem(const InsertAt: Integer);
begin
  UpdateCaption;
end;

procedure TFormMain.OnAddItem(const ItemIndex: Integer);
begin
  UpdateCaption;
end;

procedure TFormMain.OnSetProgress(const ACaption: string; const ProgressMin, ProgressMax, ProgressPosition: Integer);
begin
  StatusBar.Panels[1].Text := ACaption;
  Forms.Application.ProcessMessages;
end;

procedure TFormMain.OnRefresh;
begin
  UpdateCaption;
end;

procedure TFormMain.JvMRUManagerClick(Sender: TObject; const RecentName, Caption: string; UserData: Integer);
begin
  if CheckOpenModified then
    LoadProgram(RecentName);
end;

procedure TFormMain.acSaveAsExecute(Sender: TObject);
begin
  SaveDialog.Filename := Programhandler.Filename;
  if ExecuteSaveDialog then
  begin
    Programhandler.SaveToFile(SaveDialog.Filename);
    JvMRUManager.Add(SaveDialog.Filename, 0);
    UpdateCaption;
  end;
end;

procedure TFormMain.UpdateActionList;
begin
  acStop.Enabled := Programhandler.ActiveProgram.IsRun;
  acExtensions.Enabled := not Programhandler.IsRun;
  acRun.Enabled := Programhandler.ActiveProgram.ActiveProgram.IsPaused or not Programhandler.ActiveProgram.IsRun;
  acDebugNext.Enabled := Programhandler.ActiveProgram.IsPaused or not Programhandler.ActiveProgram.IsRun;
  acDebugCurrent.Enabled := not Programhandler.ActiveProgram.IsRun;
  acToggleBreakpoint.Enabled := Programhandler.ActiveProgram.IsPaused or not(Programhandler.ActiveProgram.IsRun);
  acEditModule.Enabled := Programhandler.ActiveProgram.SelectedCount > 0;
  acCopy.Enabled := not Programhandler.ActiveProgram.IsRun and Programhandler.ActiveProgram.CanCopy;
  acCut.Enabled := not Programhandler.ActiveProgram.IsRun and Programhandler.ActiveProgram.CanCopy;
  acPaste.Enabled := not Programhandler.ActiveProgram.IsRun and Programhandler.ActiveProgram.CanPaste;
  acDeleteSelection.Enabled := (not Programhandler.ActiveProgram.IsRun) and (Programhandler.ActiveProgram.SelectedCount > 0);
end;

procedure TFormMain.acCutExecute(Sender: TObject);
begin
  Programhandler.CutSelectionToClipboard;
  UpdateActionList;
end;

procedure TFormMain.acCopyExecute(Sender: TObject);
begin
  Programhandler.CopySelectionToClipboard;
  UpdateActionList;
end;

procedure TFormMain.acPasteExecute(Sender: TObject);
begin
  Programhandler.PasteFromClipboard;
  UpdateActionList;
end;

procedure TFormMain.acDeleteSelectionExecute(Sender: TObject);
begin
  Programhandler.DeleteSelectedItems;
end;

procedure TFormMain.acSelectAllExecute(Sender: TObject);
begin
  Programhandler.SelectAll;
end;

procedure TFormMain.acDebugNextExecute(Sender: TObject);
begin
  if Programhandler.ActiveProgram.IsRun and Programhandler.ActiveProgram.IsPaused then
  begin
    Programhandler.ActiveProgram.HaltOnNextCommand := True;
    Programhandler.ActiveProgram.IsPaused := False;
  end
  else
    StartProgram(0, True);
end;

procedure TFormMain.acDebugCurrentExecute(Sender: TObject);
begin
  if Programhandler.Selected <> nil then
    if not Programhandler.IsRun then
      StartProgram(Programhandler.IndexOf(Programhandler.Selected), True);
end;

procedure TFormMain.JvDragDrop1Drop(Sender: TObject; Pos: TPoint; Value: TStrings);
var
  M: TCommand;
  m1: TCommandTypeItem;
  li: TCommandTypeItemList;
  I: Integer;
begin
  with Programhandler do
  begin
    if Value.Count > 0 then
      Application.BringToFront;

    for I := 0 to Value.Count - 1 do
    begin
      li := CommandTypes.GetItemsByExtension(ExtractFileExt(Value[I]));
      try
        if li.Count > 1 then
          m1 := DlgSelectCommandTypeItemByExt(li, Value[I])
        else
          m1 := CommandTypes.GetItemByExtension(ExtractFileExt(Value[I]));

        if m1 <> nil then
        begin
          M := TCommand.Create(m1, Programhandler);
          M.SetFilename(Value[I]);
          Add(M);
          Programhandler.Modified := True;
        end;
      finally
        li.Free;
      end;
    end;
  end;
end;

procedure TFormMain.acTourExecute(Sender: TObject);
begin
  if (FTour <> nil) and FTour.Visible then
    TourHide(nil)
  else
    ShowTour;
end;

procedure TFormMain.ShowTour;
begin
  if FTour = nil then
  begin
    FTour := TFormTour.Create(Self);
    FTour.OnAction := TourAction;
    FTour.OnHide := TourHide;
    FTour.Parent := Self;
    FTour.Align := alRight;
    FTourSplitter := TSplitter.Create(Self);
    FTourSplitter.Parent := Self;
    FTourSplitter.Align := alRight;
    FTourSplitter.Width := Splitter1.Width;
    FTourSplitter.MinSize := FTour.Width * 3 div 4;
    FTourSplitter.ResizeStyle := rsUpdate;
  end;
  FTour.Show;
  FTourSplitter.Show;
  FTourSplitter.Left := FTour.Left - 1; // next to it
  acTour.Checked := True;
  SetTourShown;
end;

procedure TFormMain.TourHide(Sender: TObject);
begin
  FTourSplitter.Hide;
  FTour.Hide;
  acTour.Checked := False;
end;

procedure TFormMain.TourAction(AAction: TTourAction; const AFilename: string);
begin
  case AAction of
    taNew:
      acNew.Execute;
    taRun:
      acRun.Execute;
    taSave:
      acSave.Execute;
    taExtensions:
      acExtensions.Execute;
    taPasswords:
      acPasswords.Execute;
    taSchedule:
      acSchedule.Execute;
    taAiServices:
      acAIServices.Execute;
    taAiAccess:
      acAIAccess.Execute;
    taOpenTest, taOpenCommand:
      if CheckOpenModified then
        LoadProgram(AFilename);
  end;
end;

procedure TFormMain.acHelpExecute(Sender: TObject);
begin
  OpenHelp('');
end;

procedure TFormMain.acReplaceExecute(Sender: TObject);
begin
  ReplaceDialog.Position := Point(MainFormPanel.Left, MainFormPanel.Top);
  ReplaceDialog.Execute;
end;

procedure TFormMain.acReplaceScriptDirWithVariableExecute(Sender: TObject);
var
  sl: TStringList;
  ActiveDir: String;
begin
  if Varhandler.VarExists(stdcActiveScriptDir) then
  begin
    ActiveDir := Varhandler.GetVar(stdcActiveScriptDir);

    if ActiveDir <> '' then
    begin
      if MessageDlg(Format(stdMainReplaceDir, [ActiveDir, stdcActiveScriptDir]), mtConfirmation,
        [mbYes,mbNo], 0) = mrYes then
      begin

        sl := TStringList.Create;
        try
          // Get Text from Program
          Programhandler.SaveToStrings(sl);

          // Do Replace
          sl.Text := StringReplace(sl.Text, ActiveDir, '%' + stdcActiveScriptDir + '%', [rfReplaceAll, rfIgnoreCase]);

          // Set Text to Program
          Programhandler.LoadFromStrings(sl);
        finally
          sl.Free;
        end;
      end;
    end
    else
      MessageDlg(stdMainSaveFirst, mtError, [mbOK], 0);
  end;
end;

procedure TFormMain.ReplaceDialogReplace(Sender: TObject);
var
  sl: TStringList;
  Flags: TReplaceFlags;
begin
  sl := TStringList.Create;
  try
    // Get Text from Program
    Programhandler.SaveToStrings(sl);

    // Do Replace
    Flags := [];
    if not(frMatchCase in ReplaceDialog.Options) then
      Include(Flags, rfIgnoreCase);
    if frReplaceAll in ReplaceDialog.Options then
      Include(Flags, rfReplaceAll);
    sl.Text := StringReplace(sl.Text, ReplaceDialog.FindText, ReplaceDialog.ReplaceText, Flags);

    // Set Text to Program
    Programhandler.LoadFromStrings(sl);
  finally
    sl.Free;
  end;
end;

end.
