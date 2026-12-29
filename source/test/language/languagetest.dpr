(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Shows what the user interface looks like in a language, see run.py.

  languagetest forms <folder>            pictures of all forms, and a list of
                                         texts which do not fit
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
  Winapi.Windows, System.SysUtils, System.Classes, System.Types,
  System.Generics.Collections, System.Win.Registry, Vcl.Graphics, Vcl.Controls,
  Vcl.StdCtrls, Vcl.ComCtrls, Vcl.ExtCtrls, Vcl.Forms, Vcl.Menus,
  JvMenus, Vcl.Imaging.pngimage, makestudio_TLB, msGlobals, msUtils, msProgram, msLanguage, msAtoms,
  msAiServiceList, msApprovalList, msApproveRun, msAskInputs, msEditAi,
  msEditAiService, msEditComment, msEditDirectories, msEditErrorScript,
  msEditExternal, msEditFor, msEditForEach, msEditHead, msEditIf,
  msEditInclude, msEditInput, msEditKeywordsForm, msEditRaise, msEditRun,
  msEditSaveLog, msEditSchedule, msEditSecret, msEditSetVariable, msEditWhile,
  msFrmCommands, msFrmLogbook, msFrmSelectCommandTypeByExt, msInfo, msMain,
  msPluginList, msRunListEdit, msScheduleList, msSecretList, msStoreSecret,
  msVarListInspect, mshelpmergerRun, mshelpmergerWorkshopError;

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
    TFormSelectCommandtypeByExt, TAboutBox, TFormPluginList, TFormMemo,
    TFormScheduleList, TFormSecretList, TFormStoreSecret,
    TFormHelpmergerRun, TFormHelpWorkshopError);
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
    if ParamStr(1) = 'forms' then
      UseOwnSettings;
    Application.Initialize;
    StartTranslation;
    Writeln('language'#9, GetProgramLanguage);
    if ParamStr(1) = 'forms' then
    begin
      InitGlobals;
      CheckForms(ParamStr(2));
      // the main window can only be closed if it was visible
      Flush(Output);
      DeleteAtoms(GetCurrentProcessId, MainThreadID);
      TerminateProcess(GetCurrentProcess, 0);
    end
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
