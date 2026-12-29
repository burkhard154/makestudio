(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Dialog for the schedule of a script
-----------------------------------------------------------------------------*)

unit msEditSchedule;

interface

uses
  System.SysUtils, System.Classes, System.UITypes, Vcl.Controls, Vcl.Forms,
  Vcl.StdCtrls, Vcl.ComCtrls, Vcl.ExtCtrls, Vcl.Dialogs, msSchedule,
  msScheduleControls, msLanguage;

type
  TFormEditSchedule = class(TLocalizedForm)
    pnTime: TPanel;
    lbFilename: TLabel;
    edFilename: TEdit;
    btBrowse: TButton;
    btOpen: TButton;
    lbStart: TLabel;
    rbEvery: TRadioButton;
    edEvery: TEdit;
    cbEvery: TComboBox;
    rbDays: TRadioButton;
    cbDay1: TCheckBox;
    cbDay2: TCheckBox;
    cbDay3: TCheckBox;
    cbDay4: TCheckBox;
    cbDay5: TCheckBox;
    cbDay6: TCheckBox;
    cbDay7: TCheckBox;
    cbAt: TCheckBox;
    dtAt: TDateTimePicker;
    rbOther: TRadioButton;
    pnRest: TPanel;
    lbInputs: TLabel;
    lvInputs: TListView;
    btInputs: TButton;
    lbError: TLabel;
    rbCommon: TRadioButton;
    rbOwn: TRadioButton;
    edErrorScript: TEdit;
    btErrorScript: TButton;
    cbRepeat: TCheckBox;
    edRepeat: TEdit;
    cbRepeatUnit: TComboBox;
    lbOptions: TLabel;
    lbLimit: TLabel;
    edLimit: TEdit;
    cbLimit: TComboBox;
    cbApproved: TCheckBox;
    cbActive: TCheckBox;
    btOk: TButton;
    btCancel: TButton;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure edFilenameChange(Sender: TObject);
    procedure btBrowseClick(Sender: TObject);
    procedure btOpenClick(Sender: TObject);
    procedure btErrorScriptClick(Sender: TObject);
    procedure ControlClick(Sender: TObject);
    procedure btOkClick(Sender: TObject);
  private
    FIsNew: Boolean;
    FInputs: TScheduleInputs;
    function GetFilename: string;
    function GetDayBox(ADay: Integer): TCheckBox;
    procedure ShowSchedule(const ASchedule: TSchedule);
    function GetSchedule: TSchedule;
    function Save: Boolean;
    procedure UpdateControls;
  end;

// Saves the schedule. AFilename: script, can be empty and can be changed
function DlgAddSchedule(var AFilename: string): Boolean;
function DlgEditSchedule(const ASchedule: TSchedule): Boolean;

implementation

{$R *.dfm}

uses
  System.DateUtils, msScheduledRun;

resourcestring
  stdEditScheduleNew = 'New schedule';
  stdEditScheduleNoFile = 'Enter the name of the script.';
  stdEditScheduleNoDay = 'Select at least one day.';
  stdEditScheduleNoError = 'Enter the script for the message.';
  stdEditScheduleReplace = 'There is already a schedule for this script. ' +
    'Replace it?';

function DlgAddSchedule(var AFilename: string): Boolean;
var
  Form: TFormEditSchedule;
  Schedule: TSchedule;
begin
  Schedule := Default (TSchedule);
  Schedule.Script := AFilename;
  Schedule.Time.Kind := skMinutes;
  Schedule.Time.Interval := 60;
  Schedule.TimeLimit := DefaultTimeLimit;
  Schedule.IsEnabled := True;
  Form := TFormEditSchedule.Create(nil);
  try
    Form.FIsNew := True;
    Form.Caption := stdEditScheduleNew;
    Form.ShowSchedule(Schedule);
    Result := Form.ShowModal = mrOk;
    if Result then
      AFilename := Form.GetFilename;
  finally
    Form.Free;
  end;
end;

function DlgEditSchedule(const ASchedule: TSchedule): Boolean;
var
  Form: TFormEditSchedule;
begin
  Form := TFormEditSchedule.Create(nil);
  try
    Form.ShowSchedule(ASchedule);
    Result := Form.ShowModal = mrOk;
  finally
    Form.Free;
  end;
end;

procedure TFormEditSchedule.FormCreate(Sender: TObject);
begin
  FInputs := TScheduleInputs.Create(lvInputs, btInputs, []);
end;

procedure TFormEditSchedule.FormDestroy(Sender: TObject);
begin
  FInputs.Free;
end;

function TFormEditSchedule.GetFilename: string;
begin
  Result := Trim(edFilename.Text);
  if Result <> '' then
    Result := ExpandFileName(Result);
end;

// 0 = Sunday
function TFormEditSchedule.GetDayBox(ADay: Integer): TCheckBox;
begin
  if ADay = 0 then
    ADay := 7;
  Result := FindComponent('cbDay' + IntToStr(ADay)) as TCheckBox;
end;

procedure TFormEditSchedule.ShowSchedule(const ASchedule: TSchedule);
const
  MinutesPerDay = 24 * 60;
var
  I: Integer;
begin
  edFilename.Text := ASchedule.Script;
  // the script is the name of the schedule
  edFilename.ReadOnly := not FIsNew;
  edFilename.ParentColor := not FIsNew;
  btBrowse.Enabled := FIsNew;

  SetDuration(edEvery, cbEvery, 60);
  case ASchedule.Time.Kind of
    skMinutes:
      begin
        rbEvery.Checked := True;
        SetDuration(edEvery, cbEvery, ASchedule.Time.Interval);
      end;
    skDays:
      begin
        rbEvery.Checked := True;
        SetDuration(edEvery, cbEvery, ASchedule.Time.Interval * MinutesPerDay);
      end;
    skWeekly:
      rbDays.Checked := True;
    skOther:
      rbOther.Checked := True;
  end;
  for I := 0 to 6 do
    if ASchedule.Time.Kind = skWeekly then
      GetDayBox(I).Checked := ASchedule.Time.Days and (1 shl I) <> 0
    else
      GetDayBox(I).Checked := I in [1 .. 5];
  cbAt.Checked := ASchedule.Time.HasTime;
  dtAt.Time := EncodeTime(6, 0, 0, 0);
  if ASchedule.Time.HasTime then
    dtAt.Time := ASchedule.Time.Time;
  // only offered if it was changed there
  if ASchedule.Time.Kind <> skOther then
  begin
    ClientHeight := ClientHeight - (pnTime.Height - rbOther.Top);
    pnTime.Height := rbOther.Top;
    rbOther.Visible := False;
  end;

  FInputs.Values := ASchedule.Inputs;
  rbOwn.Checked := ASchedule.OnError.Filename <> '';
  rbCommon.Checked := not rbOwn.Checked;
  edErrorScript.Text := ASchedule.OnError.Filename;
  cbRepeat.Checked := ASchedule.OnError.RepeatEvery > 0;
  SetDuration(edRepeat, cbRepeatUnit, MinutesPerDay);
  if cbRepeat.Checked then
    SetDuration(edRepeat, cbRepeatUnit, ASchedule.OnError.RepeatEvery);
  SetDuration(edLimit, cbLimit, ASchedule.TimeLimit);
  cbApproved.Checked := ASchedule.Approved <> '';
  cbActive.Checked := ASchedule.IsEnabled;
  UpdateControls;
  if FIsNew then
    Exit;
  if rbEvery.Checked then
    ActiveControl := rbEvery
  else if rbDays.Checked then
    ActiveControl := rbDays
  else
    ActiveControl := rbOther;
end;

function TFormEditSchedule.GetSchedule: TSchedule;
var
  I, Minutes: Integer;
begin
  Result := Default (TSchedule);
  Result.Script := GetFilename;
  if Result.Script = '' then
    raise EScheduleError.Create(stdEditScheduleNoFile);

  if rbOther.Checked then
    Result.Time.Kind := skOther
  else if rbDays.Checked then
  begin
    Result.Time.Kind := skWeekly;
    for I := 0 to 6 do
      if GetDayBox(I).Checked then
        Result.Time.Days := Result.Time.Days or (1 shl I);
    if Result.Time.Days = 0 then
      raise EScheduleError.Create(stdEditScheduleNoDay);
  end
  else
  begin
    Minutes := GetDuration(edEvery, cbEvery);
    // the same rules as on the command line
    Result.Time.Read(['every', DurationText(Minutes)]);
  end;
  Result.Time.HasTime := cbAt.Checked;
  Result.Time.Time := EncodeTime(HourOf(dtAt.Time), MinuteOf(dtAt.Time), 0, 0);

  Result.Inputs := FInputs.Values;
  if rbOwn.Checked then
  begin
    if Trim(edErrorScript.Text) = '' then
      raise EScheduleError.Create(stdEditScheduleNoError);
    Result.OnError.Filename := Trim(edErrorScript.Text);
    if cbRepeat.Checked then
    begin
      Result.OnError.RepeatEvery := GetDuration(edRepeat, cbRepeatUnit);
      if Result.OnError.RepeatEvery = 0 then
        Result.OnError.RepeatEvery := -1; // is refused
    end;
  end;
  Result.TimeLimit := GetDuration(edLimit, cbLimit);
  Result.IsEnabled := cbActive.Checked;
end;

function TFormEditSchedule.Save: Boolean;
var
  Schedule: TSchedule;
begin
  Schedule := GetSchedule;
  Result := False;
  if FIsNew and HasSchedule(Schedule.Script) and
    (MessageDlg(stdEditScheduleReplace, mtConfirmation, [mbYes, mbNo], 0) <>
    mrYes) then
    Exit;
  if not AskScriptSecrets(Schedule.Script) or
    not AskScriptSecrets(Schedule.OnError.Filename) then
    Exit;
  AddSchedule(Schedule, ExtractFileDir(Schedule.Script), cbApproved.Checked);
  Result := True;
end;

procedure TFormEditSchedule.btOkClick(Sender: TObject);
begin
  try
    if not Save then
      ModalResult := mrNone;
  except
    on E: Exception do
    begin
      ModalResult := mrNone;
      MessageDlg(E.Message, mtInformation, [mbOK], 0);
    end;
  end;
end;

procedure TFormEditSchedule.UpdateControls;
var
  I: Integer;
begin
  edEvery.Enabled := rbEvery.Checked;
  cbEvery.Enabled := rbEvery.Checked;
  for I := 1 to 7 do
    GetDayBox(I).Enabled := rbDays.Checked;
  // a day needs a time
  if rbDays.Checked or rbEvery.Checked and (cbEvery.ItemIndex = 2) then
    cbAt.Checked := True;
  cbAt.Enabled := rbEvery.Checked and (cbEvery.ItemIndex < 2);
  dtAt.Enabled := cbAt.Checked and not rbOther.Checked;
  edErrorScript.Enabled := rbOwn.Checked;
  btErrorScript.Enabled := rbOwn.Checked;
  cbRepeat.Enabled := rbOwn.Checked;
  edRepeat.Enabled := rbOwn.Checked and cbRepeat.Checked;
  cbRepeatUnit.Enabled := edRepeat.Enabled;
end;

procedure TFormEditSchedule.ControlClick(Sender: TObject);
begin
  UpdateControls;
end;

procedure TFormEditSchedule.edFilenameChange(Sender: TObject);
begin
  FInputs.Filename := GetFilename;
end;

procedure TFormEditSchedule.btBrowseClick(Sender: TObject);
begin
  SelectScript(edFilename);
end;

procedure TFormEditSchedule.btOpenClick(Sender: TObject);
begin
  OpenScript(GetFilename);
end;

procedure TFormEditSchedule.btErrorScriptClick(Sender: TObject);
begin
  SelectScript(edErrorScript);
end;

end.
