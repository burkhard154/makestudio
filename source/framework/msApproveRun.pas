(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Window of Make Studio which asks if a script may be started by an AI tool
-----------------------------------------------------------------------------*)

unit msApproveRun;

interface

uses
  Winapi.Windows, Winapi.Messages, System.SysUtils, System.Classes,
  System.UITypes, Vcl.Controls, Vcl.Forms, Vcl.StdCtrls, Vcl.ExtCtrls,
  msApproval, msLanguage;

type
  TApproval = (apNo, apOnce, apAlways, apTimeout, apStopped);

  TFormApproveRun = class(TLocalizedForm)
    lbTitle: TLabel;
    lbPath: TLabel;
    edPath: TEdit;
    lbValues: TLabel;
    mmValues: TMemo;
    lbFile: TLabel;
    cbFile: TComboBox;
    mmText: TMemo;
    lbInfo: TLabel;
    btOnce: TButton;
    btAlways: TButton;
    btNo: TButton;
    tmState: TTimer;
    procedure FormShow(Sender: TObject);
    procedure cbFileChange(Sender: TObject);
    procedure btOnceClick(Sender: TObject);
    procedure btAlwaysClick(Sender: TObject);
    procedure btNoClick(Sender: TObject);
    procedure tmStateTimer(Sender: TObject);
  private
    FFiles: TScriptFiles;
    FApproval: TApproval;
    FIsStopped: TFunc<Boolean>;
    FIsAnswered: Boolean;
    FShown: UInt64;
    FReady: UInt64; // from when on the buttons work
    procedure Fill(const AValues: string);
    procedure WMActivate(var Message: TWMActivate); message WM_ACTIVATE;
  protected
    procedure CreateParams(var Params: TCreateParams); override;
  end;

// AValues: description and values for the user. AIsStopped is called
// repeatedly while the window is open
function DlgApproveRun(AFiles: TScriptFiles; const AValues: string;
  const AIsStopped: TFunc<Boolean>): TApproval;
// Nobody can answer without a desktop, for example in a service
function HasDesktop: Boolean;
// Characters which could change what the user sees become visible
function VisibleText(const S: string): string;

implementation

{$R *.dfm}

uses
  System.StrUtils, System.Math, msScriptFormat;

const
  // the user must have the chance to see what a key or click will do
  Delay = 1000;
  Timeout = 5 * 60 * 1000;

resourcestring
  stdApproveAlways = '"Always allow" is valid for all values, until one of ' +
    'the files in the list changes. Data and programs which the script uses ' +
    'are not compared.';
  stdApproveUnknown = '"Always allow" is not possible, because some files ' +
    'are only known during the run. They are not in the list.';
  stdApprovePrograms = 'Starts these programs:';
  stdApproveFiles = 'Files which are only known during the run:';

function VisibleText(const S: string): string;
var
  C: Char;
  Text: TStringBuilder;
begin
  Text := TStringBuilder.Create;
  try
    for C in S do
      case Ord(C) of
        9, 10, 13:
          Text.Append(C);
        0 .. 8, 11, 12, 14 .. 31, 127 .. 159, $200B .. $200F, $2028 .. $202E,
          $2060 .. $206F, $FEFF:
          Text.Append('[U+' + IntToHex(Ord(C), 4) + ']');
      else
        Text.Append(C);
      end;
    Result := Text.ToString;
  finally
    Text.Free;
  end;
end;

function HasDesktop: Boolean;
var
  Flags: TUserObjectFlags;
  Count: DWORD;
begin
  Result := GetUserObjectInformation(GetProcessWindowStation, UOI_FLAGS,
    @Flags, SizeOf(Flags), Count) and (Flags.dwFlags and WSF_VISIBLE <> 0);
end;

function DlgApproveRun(AFiles: TScriptFiles; const AValues: string;
  const AIsStopped: TFunc<Boolean>): TApproval;
var
  Form: TFormApproveRun;
begin
  Form := TFormApproveRun.Create(nil);
  try
    Form.FFiles := AFiles;
    Form.FIsStopped := AIsStopped;
    Form.Fill(AValues);
    Form.ShowModal;
    Result := Form.FApproval;
  finally
    Form.Free;
  end;
end;

procedure TFormApproveRun.CreateParams(var Params: TCreateParams);
begin
  inherited;
  // there is no main window, so this one needs its own button in the taskbar
  Params.ExStyle := Params.ExStyle or WS_EX_APPWINDOW;
  Params.WndParent := 0;
end;

procedure TFormApproveRun.Fill(const AValues: string);
var
  S, Text: string;
begin
  edPath.Text := VisibleText(FFiles.Files[0]);
  for S in FFiles.Files do
    cbFile.Items.Add(VisibleText(S));
  cbFile.ItemIndex := 0;
  cbFileChange(nil);

  Text := AValues;
  if FFiles.Programs <> nil then
    Text := Text + stdApprovePrograms + sLineBreak + '  ' +
      string.Join(sLineBreak + '  ', FFiles.Programs) + sLineBreak;
  if FFiles.Unknown <> nil then
    Text := Text + stdApproveFiles + sLineBreak + '  ' +
      string.Join(sLineBreak + '  ', FFiles.Unknown) + sLineBreak;
  mmValues.Lines.Text := VisibleText(Text);
  lbInfo.Caption := IfThen(FFiles.Unknown = nil, stdApproveAlways,
    stdApproveUnknown);
end;

procedure TFormApproveRun.cbFileChange(Sender: TObject);
var
  Filename: string;
  Lines: TStringList;
  Script: TScriptProgram;
begin
  Filename := FFiles.Files[cbFile.ItemIndex];
  Lines := TStringList.Create;
  try
    if SameText(ExtractFileExt(Filename), '.jmk') then
    begin
      Script := TScriptProgram.Create;
      try
        LoadScriptFile(Script, Filename);
        Lines.Text := Script.WriteScript(ExtractFileDir(Filename));
      finally
        Script.Free;
      end;
    end
    else
      try
        Lines.LoadFromFile(Filename, TEncoding.UTF8);
      except
        on E: EEncodingError do
          Lines.LoadFromFile(Filename, TEncoding.ANSI);
      end;
    mmText.Lines.Text := VisibleText(Lines.Text);
  finally
    Lines.Free;
  end;
  mmText.SelStart := 0;
end;

procedure TFormApproveRun.FormShow(Sender: TObject);
var
  Info: TFlashWInfo;
begin
  FShown := GetTickCount64;
  FReady := FShown + Delay;
  SetForegroundWindow(Handle);
  // Windows does not allow every program to come to the front
  Info := Default (TFlashWInfo);
  Info.cbSize := SizeOf(Info);
  Info.hwnd := Handle;
  Info.dwFlags := FLASHW_ALL or FLASHW_TIMERNOFG;
  FlashWindowEx(Info);
end;

// The window can get the focus while the user is typing somewhere else. A click
// into it is meant for it
procedure TFormApproveRun.WMActivate(var Message: TWMActivate);
begin
  inherited;
  if Message.Active = WA_ACTIVE then
  begin
    FReady := GetTickCount64 + Delay;
    btOnce.Enabled := False;
    btAlways.Enabled := False;
  end;
end;

procedure TFormApproveRun.tmStateTimer(Sender: TObject);
var
  CanRun: Boolean;
begin
  CanRun := GetTickCount64 >= FReady;
  btOnce.Enabled := CanRun;
  btAlways.Enabled := CanRun and (FFiles.Unknown = nil);

  // ShowModal forgets a click which comes while the window is opened
  if FIsAnswered then
    ModalResult := mrCancel
  else if FIsStopped() then
    FApproval := apStopped
  else if GetTickCount64 - FShown > Timeout then
    FApproval := apTimeout
  else
    Exit;
  ModalResult := mrCancel;
end;

procedure TFormApproveRun.btNoClick(Sender: TObject);
begin
  FIsAnswered := True;
  ModalResult := mrCancel;
end;

procedure TFormApproveRun.btOnceClick(Sender: TObject);
begin
  if not btOnce.Enabled then
    Exit;
  FApproval := apOnce;
  ModalResult := mrOk;
end;

procedure TFormApproveRun.btAlwaysClick(Sender: TObject);
begin
  if not btAlways.Enabled then
    Exit;
  FApproval := apAlways;
  ModalResult := mrOk;
end;

end.
