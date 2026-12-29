(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Dialog "Extra / Schedule...": scripts which the Windows Task Scheduler starts
-----------------------------------------------------------------------------*)

unit msScheduleList;

interface

uses
  System.SysUtils, System.Classes, System.UITypes, Vcl.Controls, Vcl.Forms,
  Vcl.StdCtrls, Vcl.ComCtrls, Vcl.ExtCtrls, Vcl.Dialogs, msSchedule,
  msScheduledRun, msLanguage;

type
  TFormScheduleList = class(TLocalizedForm)
    lbList: TLabel;
    lvSchedules: TListView;
    lbDetails: TLabel;
    mmDetails: TMemo;
    lbOnError: TLabel;
    btAdd: TButton;
    btChange: TButton;
    btRemove: TButton;
    btStart: TButton;
    btLog: TButton;
    btOnError: TButton;
    btClose: TButton;
    tmRefresh: TTimer;
    procedure FormCreate(Sender: TObject);
    procedure btAddClick(Sender: TObject);
    procedure btChangeClick(Sender: TObject);
    procedure btRemoveClick(Sender: TObject);
    procedure btStartClick(Sender: TObject);
    procedure btLogClick(Sender: TObject);
    procedure btOnErrorClick(Sender: TObject);
    procedure lvSchedulesKeyDown(Sender: TObject; var Key: Word;
      Shift: TShiftState);
    procedure lvSchedulesSelectItem(Sender: TObject; Item: TListItem;
      Selected: Boolean);
    procedure tmRefreshTimer(Sender: TObject);
  private
    FFilename: string; // of the program in the editor
    FCheckSaved: TFunc<Boolean>;
    FSchedules: TArray<TSchedule>;
    FRuns: TArray<TScheduledRun>;
    FIsFilling: Boolean;
    function GetIndex: Integer; // -1: nothing is selected
    procedure LoadList(const ASelected: string);
    procedure Reload;
    function IsSaved(const AFilename: string): Boolean;
    procedure ShowSelected;
    procedure ShowErrorScript;
  end;

// AFilename: program in the editor, can be empty. ACheckSaved: offers to save it,
// False if the user cancels
procedure DlgScheduleList(const AFilename: string;
  const ACheckSaved: TFunc<Boolean>);

implementation

{$R *.dfm}

uses
  System.Math, Winapi.Windows, Winapi.ShellAPI, msScheduleMessage,
  msScheduleText, msEditSchedule, msEditErrorScript;

resourcestring
  stdListScheduleOff = 'switched off';
  stdListScheduleNever = 'not started yet';
  stdListScheduleNotStarted = 'Windows could not start it';
  stdListScheduleRunning = 'is running';
  stdListScheduleStopped = 'was ended';
  stdListScheduleOk = 'successful';
  stdListScheduleFailed = 'error: %s';
  stdListScheduleRemove = 'Remove the schedule for "%s"? The script itself ' +
    'is not deleted.';

procedure DlgScheduleList(const AFilename: string;
  const ACheckSaved: TFunc<Boolean>);
var
  Form: TFormScheduleList;
begin
  Form := TFormScheduleList.Create(nil);
  try
    Form.FFilename := AFilename;
    Form.FCheckSaved := ACheckSaved;
    Form.LoadList(AFilename);
    Form.ShowErrorScript;
    Form.ShowModal;
  finally
    Form.Free;
  end;
end;

function StateText(const ASchedule: TSchedule; const ARun: TScheduledRun)
  : string;
begin
  case GetScheduleState(ASchedule, ARun) of
    ssNotStarted:
      Result := stdListScheduleNotStarted;
    ssRunning:
      Result := stdListScheduleRunning;
    ssStopped:
      Result := stdListScheduleStopped;
    ssOk:
      Result := stdListScheduleOk;
    ssFailed:
      Result := Format(stdListScheduleFailed,
        [ARun.Message.Replace(#13, '').Replace(#10, ' ')]);
  else
    Result := stdListScheduleNever;
  end;
end;

function LastStartText(const ASchedule: TSchedule; const ARun: TScheduledRun)
  : string;
begin
  if GetScheduleState(ASchedule, ARun) = ssNotStarted then
    Result := TimeText(ASchedule.LastStart)
  else if ARun.Folder = '' then
    Result := ''
  else
    Result := TimeText(ARun.Started);
end;

procedure TFormScheduleList.FormCreate(Sender: TObject);
begin
  mmDetails.ParentColor := True; // it cannot be changed
end;

function TFormScheduleList.GetIndex: Integer;
begin
  Result := lvSchedules.ItemIndex;
  if Result > High(FSchedules) then
    Result := -1;
end;

procedure TFormScheduleList.LoadList(const ASelected: string);

  procedure SetText(AItem: TListItem; AColumn: Integer; const AText: string);
  begin
    // without a change it does not flicker
    if AItem.SubItems[AColumn] <> AText then
      AItem.SubItems[AColumn] := AText;
  end;

var
  Schedules: TArray<TSchedule>;
  Item: TListItem;
  I, Selected: Integer;
  S: string;
begin
  Schedules := ListSchedules;
  SetLength(FRuns, Length(Schedules));
  Selected := 0;
  for I := 0 to High(Schedules) do
  begin
    FRuns[I] := GetLastRun(Schedules[I].Script);
    if SameFileName(Schedules[I].Script, ASelected) then
      Selected := I;
  end;
  FSchedules := Schedules;

  FIsFilling := True;
  try
    while lvSchedules.Items.Count > Length(FSchedules) do
      lvSchedules.Items.Delete(lvSchedules.Items.Count - 1);
    while lvSchedules.Items.Count < Length(FSchedules) do
    begin
      Item := lvSchedules.Items.Add;
      for I := 1 to lvSchedules.Columns.Count - 1 do
        Item.SubItems.Add('');
    end;
    for I := 0 to High(FSchedules) do
    begin
      Item := lvSchedules.Items[I];
      S := ExtractFileName(FSchedules[I].Script);
      if Item.Caption <> S then
        Item.Caption := S;
      SetText(Item, 0, FSchedules[I].Time.Text);
      if not FSchedules[I].IsEnabled then
        S := stdListScheduleOff
      else if FSchedules[I].NextStart = 0 then
        S := ''
      else
        S := TimeText(FSchedules[I].NextStart);
      SetText(Item, 1, S);
      SetText(Item, 2, LastStartText(FSchedules[I], FRuns[I]));
      SetText(Item, 3, StateText(FSchedules[I], FRuns[I]));
    end;
    if (FSchedules <> nil) and (lvSchedules.ItemIndex <> Selected) then
    begin
      lvSchedules.ItemIndex := Selected;
      lvSchedules.Selected.Focused := True;
      lvSchedules.Selected.MakeVisible(False);
    end;
  finally
    FIsFilling := False;
  end;
  ShowSelected;
end;

procedure TFormScheduleList.Reload;
begin
  if GetIndex >= 0 then
    LoadList(FSchedules[GetIndex].Script)
  else
    LoadList('');
end;

// The file is started, not the program in the editor
function TFormScheduleList.IsSaved(const AFilename: string): Boolean;
begin
  Result := (AFilename = '') or not SameFileName(AFilename, FFilename) or
    FCheckSaved();
end;

procedure TFormScheduleList.ShowSelected;
var
  I: Integer;
  S: string;
begin
  I := GetIndex;
  S := '';
  if I >= 0 then
    S := string.Join(sLineBreak, ScheduleText(FSchedules[I], FRuns[I]));
  // otherwise the text would scroll back every few seconds
  if mmDetails.Text <> S then
    mmDetails.Text := S;
  btChange.Enabled := I >= 0;
  btRemove.Enabled := I >= 0;
  btStart.Enabled := (I >= 0) and FSchedules[I].IsEnabled and
    not FSchedules[I].IsRunning;
  btLog.Enabled := (I >= 0) and (FRuns[I].Folder <> '') and
    FileExists(FRuns[I].LogFile);
end;

procedure TFormScheduleList.ShowErrorScript;
begin
  lbOnError.Caption := ErrorScriptText(LoadErrorScript)[0];
end;

procedure TFormScheduleList.tmRefreshTimer(Sender: TObject);
begin
  // not while another dialog is open
  if not Active then
    Exit;
  try
    Reload;
  except
    // once is enough
    on E: Exception do
    begin
      tmRefresh.Enabled := False;
      MessageDlg(E.Message, mtError, [mbOK], 0);
    end;
  end;
end;

procedure TFormScheduleList.lvSchedulesSelectItem(Sender: TObject;
  Item: TListItem; Selected: Boolean);
begin
  if not FIsFilling then
    ShowSelected;
end;

procedure TFormScheduleList.lvSchedulesKeyDown(Sender: TObject; var Key: Word;
  Shift: TShiftState);
begin
  if (Key = vkDelete) and (Shift = []) then
    btRemoveClick(nil);
end;

procedure TFormScheduleList.btAddClick(Sender: TObject);
var
  Filename: string;
begin
  // the program in the editor, if it has no schedule yet
  Filename := FFilename;
  if (Filename <> '') and HasSchedule(Filename) then
    Filename := '';
  if IsSaved(Filename) and DlgAddSchedule(Filename) then
    LoadList(Filename);
  lvSchedules.SetFocus;
end;

procedure TFormScheduleList.btChangeClick(Sender: TObject);
begin
  if (GetIndex < 0) or not IsSaved(FSchedules[GetIndex].Script) then
    Exit;
  if DlgEditSchedule(FSchedules[GetIndex]) then
    Reload;
end;

procedure TFormScheduleList.btRemoveClick(Sender: TObject);
var
  I: Integer;
  Next: string;
begin
  I := GetIndex;
  if (I < 0) or (MessageDlg(Format(stdListScheduleRemove,
    [ExtractFileName(FSchedules[I].Script)]), mtConfirmation, [mbYes, mbNo], 0)
    <> mrYes) then
    Exit;
  Next := '';
  if Length(FSchedules) > 1 then
    Next := FSchedules[IfThen(I < High(FSchedules), I + 1, I - 1)].Script;
  RemoveSchedule(FSchedules[I].Script);
  LoadList(Next);
  lvSchedules.SetFocus;
end;

procedure TFormScheduleList.btStartClick(Sender: TObject);
begin
  if not IsSaved(FSchedules[GetIndex].Script) then
    Exit;
  StartSchedule(FSchedules[GetIndex].Script);
  Reload;
  lvSchedules.SetFocus;
end;

procedure TFormScheduleList.btLogClick(Sender: TObject);
begin
  ShellExecute(Handle, 'open', PChar(FRuns[GetIndex].LogFile), nil, nil,
    SW_SHOW);
end;

procedure TFormScheduleList.btOnErrorClick(Sender: TObject);
begin
  if DlgEditErrorScript then
    ShowErrorScript;
end;

end.
