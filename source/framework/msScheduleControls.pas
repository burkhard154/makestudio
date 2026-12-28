(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Common parts of the dialogs for schedules
-----------------------------------------------------------------------------*)

unit msScheduleControls;

interface

uses
  System.SysUtils, Vcl.Controls, Vcl.StdCtrls, Vcl.ComCtrls, Vcl.AppEvnts,
  msInputs;

type
  // List with the inputs of a script, and a button to change them
  TScheduleInputs = class
  private
    FEvents: TApplicationEvents;
    FList: TListView;
    FButton: TButton;
    FGiven: TArray<string>;
    FFilename: string;
    FInputs: TArray<TInputDescription>; // which can be changed
    FIsReadable: Boolean;
    FValues: TArray<string>; // NAME=value, also of a previous script
    function FindValue(const AName: string; out AValue: string): Boolean;
    function GetValues: TArray<string>;
    procedure SetFilename(const AFilename: string);
    procedure SetValues(const AValues: TArray<string>);
    procedure FillList;
    procedure EditClick(Sender: TObject);
    procedure Activated(Sender: TObject);
  public
    // AGiven: names of inputs which Make Studio sets
    constructor Create(AList: TListView; AButton: TButton;
      const AGiven: array of string);
    destructor Destroy; override;
    property Filename: string read FFilename write SetFilename;
    // without those which the script does not have
    property Values: TArray<string> read GetValues write SetValues;
  end;

procedure SelectScript(AEdit: TEdit);
procedure OpenScript(const AFilename: string);
// Asks for passwords which are not stored. False: the user does not want to
function AskScriptSecrets(const AFilename: string): Boolean;
// Number and unit: minutes, hours, days
function GetDuration(AEdit: TEdit; AUnit: TComboBox): Integer;
procedure SetDuration(AEdit: TEdit; AUnit: TComboBox; AMinutes: Integer);

implementation

uses
  System.StrUtils, System.UITypes, Winapi.Windows, Winapi.ShellAPI, Vcl.Forms,
  Vcl.Dialogs, msDescribe, msSecrets, msAskInputs, msStoreSecret, msSchedule;

resourcestring
  stdScheduleInputDefault = '%s (default)';
  stdScheduleInputNoValue = 'missing';
  stdScheduleInputGiven = 'set by Make Studio';
  stdScheduleOpenMissing = 'The script "%s" does not exist.';

const
  Units = 'mhd';

{ TScheduleInputs }

constructor TScheduleInputs.Create(AList: TListView; AButton: TButton;
  const AGiven: array of string);
var
  S: string;
begin
  inherited Create;
  FList := AList;
  FButton := AButton;
  for S in AGiven do
    FGiven := FGiven + [S];
  FList.OnDblClick := EditClick;
  FButton.OnClick := EditClick;
  FEvents := TApplicationEvents.Create(nil);
  FEvents.OnActivate := Activated;
  FillList;
end;

destructor TScheduleInputs.Destroy;
begin
  FEvents.Free;
  inherited;
end;

// The script can have been changed in another window
procedure TScheduleInputs.Activated(Sender: TObject);
begin
  FillList;
end;

function TScheduleInputs.FindValue(const AName: string;
  out AValue: string): Boolean;
var
  S: string;
begin
  for S in FValues do
    if SameText(S.Substring(0, S.IndexOf('=')), AName) then
    begin
      AValue := S.Substring(S.IndexOf('=') + 1);
      Exit(True);
    end;
  Result := False;
end;

function TScheduleInputs.GetValues: TArray<string>;
var
  D: TInputDescription;
  S: string;
begin
  if not FIsReadable then
    Exit(FValues);
  Result := nil;
  for D in FInputs do
    if FindValue(D.Name, S) then
      Result := Result + [D.Name + '=' + S];
end;

procedure TScheduleInputs.SetValues(const AValues: TArray<string>);
begin
  FValues := AValues;
  FillList;
end;

procedure TScheduleInputs.SetFilename(const AFilename: string);
begin
  if AFilename = FFilename then
    Exit;
  FFilename := AFilename;
  FillList;
end;

procedure TScheduleInputs.FillList;

  procedure Add(const AName, AValue: string);
  var
    Item: TListItem;
  begin
    Item := FList.Items.Add;
    Item.Caption := AName;
    Item.SubItems.Add(AValue.Replace(#13, '').Replace(#10, ' '));
  end;

var
  D: TInputDescription;
  S: string;
begin
  FInputs := nil;
  FIsReadable := False;
  FList.Items.BeginUpdate;
  try
    FList.Items.Clear;
    if FileExists(FFilename) then
      try
        for D in ReadInputs(FFilename) do
          if D.IsInput then
            if MatchText(D.Name, FGiven) then
              Add(D.Name, stdScheduleInputGiven)
            else
            begin
              FInputs := FInputs + [D];
              if not FindValue(D.Name, S) then
                if D.HasDefault then
                  S := Format(stdScheduleInputDefault, [D.Default])
                else
                  S := stdScheduleInputNoValue;
              Add(D.Name, S);
            end;
        FIsReadable := True;
      except
        // the same error follows when the schedule is saved
        on E: Exception do
          FInputs := nil;
      end;
  finally
    FList.Items.EndUpdate;
  end;
  FButton.Enabled := FInputs <> nil;
end;

procedure TScheduleInputs.EditClick(Sender: TObject);
var
  Changed: TArray<string>;
begin
  if FInputs = nil then
    Exit;
  Changed := Values;
  if EditInputs(FInputs, ExtractFileDir(FFilename), Changed) then
    Values := Changed;
end;

{ Scripts }

procedure SelectScript(AEdit: TEdit);
var
  Dialog: TOpenDialog;
begin
  Dialog := TOpenDialog.Create(nil);
  try
    Dialog.Filter := 'Make Studio (*.ms;*.jmk)|*.ms;*.jmk|*.*|*.*';
    Dialog.Options := [ofFileMustExist, ofHideReadOnly, ofEnableSizing];
    Dialog.FileName := Trim(AEdit.Text);
    if Dialog.Execute(GetParentForm(AEdit).Handle) then
      AEdit.Text := Dialog.FileName;
  finally
    Dialog.Free;
  end;
end;

procedure OpenScript(const AFilename: string);
begin
  if FileExists(AFilename) then
    ShellExecute(Application.Handle, 'open', PChar(Application.ExeName),
      PChar('"' + AFilename + '"'), nil, SW_SHOW)
  else
    MessageDlg(Format(stdScheduleOpenMissing, [AFilename]), mtInformation,
      [mbOK], 0);
end;

function AskScriptSecrets(const AFilename: string): Boolean;
var
  D: TInputDescription;
begin
  if FileExists(AFilename) then
    for D in ReadInputs(AFilename) do
      if D.IsSecret and not D.Optional and not IsSecretStored(D.StoredName) and
        not DlgMissingSecret(D, AFilename) then
        Exit(False);
  Result := True;
end;

{ Durations }

function GetDuration(AEdit: TEdit; AUnit: TComboBox): Integer;
begin
  Result := ReadDuration(Trim(AEdit.Text) + Units[AUnit.ItemIndex + 1]);
end;

procedure SetDuration(AEdit: TEdit; AUnit: TComboBox; AMinutes: Integer);
var
  S: string;
begin
  S := DurationText(AMinutes);
  AEdit.Text := Copy(S, 1, Length(S) - 1);
  AUnit.ItemIndex := Pos(S[Length(S)], Units) - 1;
end;

end.
