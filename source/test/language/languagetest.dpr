(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Shows what the user interface looks like in a language, see run.py.

  languagetest forms <folder>            pictures of all forms, and a list of
                                         texts which do not fit
  languagetest dialogs <folder>          pictures of the dialogs of all commands
  languagetest scripts <list> <folder>   loads and saves scripts (one path per
                                         line), and a script with a new command
                                         of every type

The language comes from the environment variable MAKESTUDIO_LANGUAGE. The
program must be in the folder of makestudio.exe.
-----------------------------------------------------------------------------*)

program languagetest;

{$APPTYPE CONSOLE}
{$R ..\..\framework\makestudio.tlb}
{$R ..\..\framework\msver.res}

uses
  Winapi.Windows, Winapi.Messages, System.SysUtils, System.Classes, System.Types,
  System.Generics.Collections, System.Win.Registry, Vcl.Graphics, Vcl.Controls,
  Vcl.StdCtrls, Vcl.ComCtrls, Vcl.ExtCtrls, Vcl.Forms, Vcl.Menus,
  Vcl.Imaging.pngimage, JvMenus, makestudio_TLB, msGlobals, msUtils,
  msProgram, msLanguage, msLanguageSettings, msAtoms,
  msScriptFormat, msExtensions, msExtensionCatalog,
  msAiServiceList, msApprovalList, msApproveRun, msAskInputs, msEditAi,
  msEditAiService, msEditComment, msEditDirectories, msEditErrorScript,
  msEditExternal, msEditFor, msEditForEach, msEditHead, msEditIf,
  msEditInclude, msEditInput, msEditKeywordsForm, msEditNewExtension, msEditRaise, msEditRun,
  msEditSaveLog, msEditSchedule, msEditSecret, msEditSetVariable, msEditWhile,
  msFrmCommands, msFrmLogbook, msFrmSelectCommandTypeByExt, msInfo, msMain,
  msExtensionList, msRunListEdit, msScheduleList, msTour, msSecretList, msStoreSecret,
  msVarListInspect, msHelpPages;

type
  THackControl = class(TControl);

const
  Forms: array [0 .. 32] of TFormClass = (TFormAiServiceList,
    TFormApprovalList, TFormApproveRun, TFormAskInputs, TFormEditAi,
    TFormEditAiService, TFormEditComment, TFormEditDirectories,
    TFormEditErrorScript, TFormEditExternal, TFormEditFor, TFormEditForEach,
    TFormEditHead, TFormEditIf, TFormEditInclude, TFormEditInput, TFormKeywords,
    TFormEditRaise, TFormEditRun, TFormEditSaveLog, TFormEditSchedule,
    TFormEditSecret, TFormEditSetVariable, TFormEditWhile,
    TFormSelectCommandtypeByExt, TAboutBox, TFormExtensionList, TFormMemo,
    TFormScheduleList, TFormSecretList, TFormStoreSecret,
    TFormNewExtension, TFormTour);
  TestKey = 'Software\makestudio-languagetest';

procedure AddLogLine(S: string);
begin
end;

procedure AddLogLines(sl: TStringList);
begin
end;

procedure NoLog;
begin
end;

function PrintWindow(AWnd: HWND; ADC: HDC; AFlags: UINT): BOOL; stdcall;
  external user32;

function RegOverridePredefKey(AKey, ANewKey: HKEY): Longint; stdcall;
  external 'advapi32.dll';

// The settings of the user are neither read nor changed. This stays so until
// the end of the program, the forms save their settings very late. run.py
// deletes the key
procedure UseOwnSettings;
var
  Key: HKEY;
begin
  if (RegCreateKeyEx(HKEY_CURRENT_USER, TestKey, 0, nil, 0, KEY_ALL_ACCESS, nil,
    Key, nil) <> 0) or (RegOverridePredefKey(HKEY_CURRENT_USER, Key) <> 0) then
    RaiseLastOSError;
end;

{ Forms }

function GetNeededSize(AControl: TControl): TPoint;
var
  Bitmap: TBitmap;
  R: TRect;
  Flags: Cardinal;
begin
  Bitmap := TBitmap.Create;
  try
    Bitmap.Canvas.Font := THackControl(AControl).Font;
    R := Rect(0, 0, 0, 0);
    Flags := DT_CALCRECT;
    if AControl is TLabel then
      if TLabel(AControl).WordWrap then
      begin
        R.Right := AControl.Width;
        Flags := Flags or DT_WORDBREAK;
      end;
    DrawText(Bitmap.Canvas.Handle, PChar(THackControl(AControl).Caption), -1, R,
      Flags);
    Result := R.BottomRight;
  finally
    Bitmap.Free;
  end;
  if (AControl is TCheckBox) or (AControl is TRadioButton) then
    Inc(Result.X, MulDiv(18, Screen.PixelsPerInch, 96))
  else if AControl is TButton then
    Inc(Result.X, MulDiv(10, Screen.PixelsPerInch, 96));
end;

procedure CheckControls(const AForm: string; AParent: TWinControl;
  AKeys: TStrings);
var
  I, J: Integer;
  C, D: TControl;
  Size: TPoint;
  R: TRect;
  S: string;
begin
  for I := 0 to AParent.ControlCount - 1 do
  begin
    C := AParent.Controls[I];
    if not C.Visible and not (C is TTabSheet) then
      Continue;
    if (C is TLabel) or (C is TButton) or (C is TCheckBox) or (C is TRadioButton)
    then
    begin
      S := THackControl(C).Caption;
      Size := GetNeededSize(C);
      if (Size.X > C.Width + 1) or (C is TLabel) and (Size.Y > C.Height + 1)
      then
        Writeln(AForm, #9, C.Name, #9'does not fit');
      if C.Left + C.Width > AParent.ClientWidth then
        Writeln(AForm, #9, C.Name, #9'is cut off');
      for J := 0 to AParent.ControlCount - 1 do
      begin
        D := AParent.Controls[J];
        if (D <> C) and D.Visible and (D.Align <> alClient) and
          IntersectRect(R, C.BoundsRect, D.BoundsRect) then
          Writeln(AForm, #9, C.Name, #9'overlaps ', D.Name);
      end;
      if GetHotKey(S) <> '' then
        AKeys.Add(AnsiUpperCase(GetHotKey(S)));
    end;
    if C is TWinControl then
      CheckControls(AForm, TWinControl(C), AKeys);
  end;
end;

procedure CheckForm(AForm: TForm; const AFolder: string);
var
  Keys: TStringList;
  Bitmap: TBitmap;
  Png: TPngImage;
  I: Integer;
begin
  Keys := TStringList.Create;
  try
    CheckControls(AForm.ClassName, AForm, Keys);
    Keys.Sort;
    for I := 1 to Keys.Count - 1 do
      if Keys[I] = Keys[I - 1] then
        Writeln(AForm.ClassName, #9, Keys[I], #9'access key is used twice');
  finally
    Keys.Free;
  end;
  Bitmap := AForm.GetFormImage;
  Png := TPngImage.Create;
  try
    Png.Assign(Bitmap);
    Png.SaveToFile(AFolder + '\' + AForm.ClassName + '.png');
  finally
    Png.Free;
    Bitmap.Free;
  end;
end;

procedure WriteMenu(AItem: TMenuItem; const APath: string);
var
  I: Integer;
begin
  for I := 0 to AItem.Count - 1 do
    if AItem[I].Caption <> '-' then
    begin
      Writeln('menu'#9, APath, AItem[I].Caption, #9, AItem[I].Hint);
      WriteMenu(AItem[I], APath + AItem[I].Caption + ' / ');
    end;
end;

procedure CheckForms(const AFolder: string);
var
  FormClass: TFormClass;
  Form: TForm;
begin
  Application.CreateForm(TFormMain, FormMain);
  WriteMenu(FormMain.JvMainMenu1.Items, '');
  // these belong to the main window
  CheckForm(FormCommands, AFolder);
  CheckForm(FormVarlistInspect, AFolder);
  for FormClass in Forms do
    try
      Form := FormClass.Create(nil);
      try
        Writeln('form'#9, FormClass.ClassName, #9, Form.Caption);
        CheckForm(Form, AFolder);
      finally
        Form.Free;
      end;
    except
      on E: Exception do
        Writeln(FormClass.ClassName, #9#9, E.ClassName, ': ', E.Message);
    end;
end;

{ Scripts }

procedure SaveScripts(const AList, AFolder: string);
var
  Files: TStringList;
  I: Integer;
begin
  InitializeApplication;
  Files := TStringList.Create;
  try
    Files.LoadFromFile(AList, TEncoding.UTF8);
    for I := 0 to Files.Count - 1 do
      if Programhandler.LoadFromFile(Files[I]) then
      begin
        Programhandler.SaveToStrings(Files);
        Files.SaveToFile(Format('%s\%.3d.txt', [AFolder, I]), TEncoding.UTF8);
        Files.LoadFromFile(AList, TEncoding.UTF8);
      end;
    Programhandler.New;
    for I := 0 to CommandTypes.Count - 1 do
      try
        Programhandler.Add(TCommand.Create(CommandTypes[I], Programhandler));
      except
        on E: Exception do
          Writeln('not created'#9, CommandTypes[I].Identifier, #9, E.Message);
      end;
    Programhandler.SaveToStrings(Files);
    Files.SaveToFile(AFolder + '\new.txt', TEncoding.UTF8);
    Programhandler.SaveToFile(AFolder + '\new.ms');
  finally
    Files.Free;
  end;
end;

type
  // Photographs every window which appears, and closes it
  TCameraThread = class(TThread)
  protected
    procedure Execute; override;
  public
    Folder, Name: string;
    Handled: TList<HWND>;
    Number: Integer;
  end;

function FindWindowOfProcess(AWnd: HWND; AParam: LPARAM): BOOL; stdcall;
var
  Camera: TCameraThread;
  ID: DWORD;
  R: TRect;
  Bitmap: TBitmap;
  Png: TPngImage;
  Text: array [0 .. 255] of Char;
begin
  Result := True;
  Camera := TCameraThread(AParam);
  GetWindowThreadProcessId(AWnd, ID);
  if (ID <> GetCurrentProcessId) or not IsWindowVisible(AWnd) or
    Camera.Handled.Contains(AWnd) then
    Exit;
  GetClassName(AWnd, Text, Length(Text));
  if SameText(Text, 'TApplication') or string(Text).StartsWith('ConsoleWindow')
    or string(Text).StartsWith('tooltips') then
    Exit;
  Camera.Handled.Add(AWnd);
  Inc(Camera.Number);
  SetWindowPos(AWnd, 0, -9000, 0, 0, 0, SWP_NOSIZE or SWP_NOZORDER or
    SWP_NOACTIVATE);
  Sleep(300);
  RedrawWindow(AWnd, nil, 0, RDW_INVALIDATE or RDW_UPDATENOW or
    RDW_ALLCHILDREN);
  GetWindowRect(AWnd, R);
  Bitmap := TBitmap.Create;
  Png := TPngImage.Create;
  try
    Bitmap.SetSize(R.Width, R.Height);
    Bitmap.Canvas.Lock;
    PrintWindow(AWnd, Bitmap.Canvas.Handle, 2);
    Bitmap.Canvas.Unlock;
    Png.Assign(Bitmap);
    Png.SaveToFile(Format('%s\%.2d %s.png', [Camera.Folder,
      Camera.Number, Camera.Name]));
  finally
    Png.Free;
    Bitmap.Free;
  end;
  PostMessage(AWnd, WM_CLOSE, 0, 0);
end;

procedure TCameraThread.Execute;
var
  I: Integer;
begin
  Handled := TList<HWND>.Create;
  while not Terminated do
  begin
    Sleep(20);
    // Windows uses the same handle again
    for I := Handled.Count - 1 downto 0 do
      if not IsWindow(Handled[I]) then
        Handled.Delete(I);
    EnumWindows(@FindWindowOfProcess, LPARAM(Self));
  end;
  Handled.Free;
end;

// The dialogs of all commands, also the ones of the plugins
type
  TEmptyForm = class(TForm)
  public
    constructor Create(AOwner: TComponent); override;
  end;

constructor TEmptyForm.Create(AOwner: TComponent);
begin
  CreateNew(AOwner);
end;

// Descriptions as the dialogs show them. "=" separates the English text
procedure PrintExtension(const AFolder: string);
var
  Extension: TExtensionFolder;
  Command: TCommandDescription;
  D: TExtensionDescription;
  I: Integer;
begin
  Extension := LoadExtensionFolder(AFolder);
  Writeln('extension'#9, GetExtensionText(Extension));
  for Command in Extension.Commands do
  begin
    D := TExtensionDescription(Command);
    Writeln(D.Name, #9, D.LocalText, '=', D.Text);
    Writeln(D.Name, ' result'#9, D.LocalResultText, '=', D.ResultText);
    for I := 0 to High(D.Items) do
      Writeln(D.Name, ' ', D.LocalItems[I].Name, #9,
        D.LocalItems[I].Description, '=', D.Items[I].Description);
  end;
end;

procedure ShowDialogs(const AFolder: string);
var
  Camera: TCameraThread;
  Command: TCommand;
  Main: TEmptyForm;
  I: Integer;
begin
  // the dialogs of extensions are centered on it, it stays hidden
  Application.ShowMainForm := False;
  Application.CreateForm(TEmptyForm, Main);
  Camera := TCameraThread.Create(True);
  Camera.Folder := AFolder;
  Camera.Name := 'start';
  Camera.Start;
  InitGlobals(mkCommandLine);
  InitializeApplication;
  for I := 0 to CommandTypes.Count - 1 do
    try
      Programhandler.New;
      Camera.Name := CommandTypes[I].Identifier;
      Command := TCommand.Create(CommandTypes[I], Programhandler);
      Programhandler.Add(Command);
      Writeln('dialog'#9, CommandTypes[I].Identifier, #9, Command.Edit);
    except
      on E: Exception do
        Writeln('no dialog'#9, CommandTypes[I].Identifier, #9, E.Message);
    end;
  Camera.Terminate;
  Camera.WaitFor;
end;

procedure Quit;
begin
  Flush(Output);
  DeleteAtoms(GetCurrentProcessId, MainThreadID);
  TerminateProcess(GetCurrentProcess, 0);
end;

begin
  _AddLog := AddLogLine;
  _AddLogStrings := AddLogLines;
  _ClearLog := NoLog;
  _SaveLogAuto := NoLog;
  ProgramAddLog := AddLogLine;
  ProgramClearLog := NoLog;
  SetConsoleOutputCP(CP_UTF8);
  SetTextCodePage(Output, CP_UTF8);
  try
    if ParamStr(1) <> 'scripts' then
      UseOwnSettings;
    Application.Initialize;
    StartUserLanguage;
    Writeln('language'#9, GetProgramLanguage);
    if ParamStr(1) = 'forms' then
    begin
      InitGlobals;
      CheckForms(ParamStr(2));
      // the main window can only be closed if it was visible
      Quit;
    end
    else if ParamStr(1) = 'dialogs' then
    begin
      // there is no main window for the menu items of the plugins
      ShowDialogs(ParamStr(2));
    end
    else if ParamStr(1) = 'catalog' then
    begin
      for var Entry in LoadCatalog(ParamStr(2)).Entries do
        Writeln(Entry.Name, #9, Entry.LocalDescription, #9,
          string.Join(',', Entry.Languages), #9, Entry.Matches('kopiert'));
      Quit;
    end
    else if ParamStr(1) = 'help' then
    begin
      InitGlobals;
      Writeln(CreateHelp(ParamStr(2)));
      Quit;
    end
    else if ParamStr(1) = 'extension' then
    begin
      PrintExtension(ParamStr(2));
      Quit;
    end
    else if ParamStr(1) <> 'scripts' then
      raise Exception.Create('Unknown: ' + ParamStr(1))
    else
    begin
      InitGlobals(mkCommandLine);
      SaveScripts(ParamStr(2), ParamStr(3));
    end;
    FinalizeApplication;
    FreeGlobals;
  except
    on E: Exception do
    begin
      Writeln('ERROR'#9, E.ClassName, #9, E.Message);
      ExitCode := 1;
    end;
  end;
end.
