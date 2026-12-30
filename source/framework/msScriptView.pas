(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Shows the active program in the readable format (*.ms), read-only. The text is
the same as in a saved file. See doc/script-format.md.
-----------------------------------------------------------------------------*)

unit msScriptView;

interface

uses
  System.Classes, System.SysUtils, System.UITypes, Vcl.Controls, Vcl.ExtCtrls,
  Vcl.Graphics, SynEdit, SynEditTypes, SynEditHighlighter, SynFunc,
  Winapi.Messages, msProgram;

type
  TScriptTokenKind = (stkSpace, stkText, stkCommand, stkParam, stkString,
    stkValue, stkComment);

  // Colors of the readable format
  TSynScriptSyn = class(TSynCustomHighlighter)
  private
    // quotes at the start of a longer text, 0 = not in a longer text
    FFence: Integer;
    FKind: TScriptTokenKind;
    FAttributes: array [TScriptTokenKind] of TSynHighlighterAttributes;
    function IsCommandPosition: Boolean;
  public
    class function GetFriendlyLanguageName: string; override;
    class function GetLanguageName: string; override;
    constructor Create(AOwner: TComponent); override;
    function GetDefaultAttribute(Index: Integer): TSynHighlighterAttributes;
      override;
    function GetEol: Boolean; override;
    function GetRange: Pointer; override;
    procedure SetRange(Value: Pointer); override;
    procedure ResetRange; override;
    function GetTokenAttribute: TSynHighlighterAttributes; override;
    function GetTokenKind: TSynNativeInt; override;
    procedure Next; override;
  end;

  // The shortcuts of the main menu, for example Del, belong to the list of
  // commands and must not work while the cursor is in the text
  TScriptEdit = class(TSynEdit)
  private
    procedure CNKeyDown(var Message: TWMKeyDown); message CN_KEYDOWN;
  end;

  TSelectCommandEvent = procedure(Sender: TObject; AIndex: Integer) of object;

  TScriptView = class(TPanel, IProgramNotification)
  private
    FEditor: TSynEdit;
    FTimer: TTimer;
    FTextChanged: Boolean;
    FUpdating: Boolean;
    FLines: TArray<Integer>; // first line of every command
    FPosition: Integer; // command which is executed, or -1
    FOnSelectCommand: TSelectCommandEvent;
    procedure CopyClick(Sender: TObject);
    procedure SelectAllClick(Sender: TObject);
    procedure Changed(ATextChanged: Boolean);
    procedure TimerEvent(Sender: TObject);
    procedure UpdateText;
    procedure ShowCommand(AIndex: Integer);
    function CommandOfLine(ALine: Integer): Integer;
    procedure EditorStatusChange(Sender: TObject; Changes: TSynStatusChanges);
    procedure EditorLineColors(Sender: TObject; Line: TSynNativeInt;
      var Special: Boolean; var FG, BG: TColor);
  protected
    procedure OnBeforeStartProgram; stdcall;
    procedure OnAfterStopProgram; stdcall;
    procedure OnProgramPaused; stdcall;
    procedure OnSetProgramPosition(const ItemIndex: Integer); stdcall;
    procedure OnSetProgress(const ACaption: string; const ProgressMin,
      ProgressMax, ProgressPosition: Integer); stdcall;
    procedure OnClearItems; stdcall;
    procedure OnRefresh; stdcall;
    procedure OnAddItem(const ItemIndex: Integer); stdcall;
    procedure OnInsertItem(const InsertAt: Integer); stdcall;
    procedure OnDeleteItem(const ItemIndex: Integer); stdcall;
    procedure OnItemChanged(const ItemIndex: Integer); stdcall;
    procedure OnExchangeItem(const Index1, Index2: Integer); stdcall;
    procedure OnSelectionChanged(const ItemIndex: Integer); stdcall;
    procedure OnNotify(const Notification: Integer;
      const Param: OleVariant); stdcall;
    procedure CMVisibleChanged(var Message: TMessage);
      message CM_VISIBLECHANGED;
  public
    constructor Create(AOwner: TComponent); override;
    property Editor: TSynEdit read FEditor;
    // the user moved the cursor to another command
    property OnSelectCommand: TSelectCommandEvent read FOnSelectCommand
      write FOnSelectCommand;
  end;

implementation

uses
  Winapi.Windows, System.Math, Vcl.Forms, Vcl.Menus, msGlobals, msScriptFormat,
  msLanguage;

resourcestring
  stdScriptCopy = 'Copy';
  stdScriptSelectAll = 'Select all';

const
  SelectedColor = $00FCEBD9; // light blue
  PositionColor = $00C8F0C8; // light green

{ TSynScriptSyn }

class function TSynScriptSyn.GetFriendlyLanguageName: string;
begin
  Result := 'Make Studio Script';
end;

class function TSynScriptSyn.GetLanguageName: string;
begin
  Result := 'MakeStudio';
end;

constructor TSynScriptSyn.Create(AOwner: TComponent);

  procedure Add(AKind: TScriptTokenKind; const AName: string; AColor: TColor;
    AStyle: TFontStyles = []);
  begin
    FAttributes[AKind] := TSynHighlighterAttributes.Create(AName, AName);
    FAttributes[AKind].Foreground := AColor;
    FAttributes[AKind].Style := AStyle;
    AddAttribute(FAttributes[AKind]);
  end;

begin
  inherited Create(AOwner);
  Add(stkSpace, 'Space', clNone);
  Add(stkText, 'Text', clNone);
  Add(stkCommand, 'Command', clNavy, [TFontStyle.fsBold]);
  Add(stkParam, 'Parameter', clTeal);
  Add(stkString, 'String', $002222A0);
  Add(stkValue, 'Value', clPurple);
  Add(stkComment, 'Comment', clGreen, [TFontStyle.fsItalic]);
  SetAttributesOnChange(DefHighlightChange);
end;

function TSynScriptSyn.GetDefaultAttribute(Index: Integer)
  : TSynHighlighterAttributes;
begin
  case Index of
    SYN_ATTR_COMMENT:
      Result := FAttributes[stkComment];
    SYN_ATTR_KEYWORD:
      Result := FAttributes[stkCommand];
    SYN_ATTR_STRING:
      Result := FAttributes[stkString];
    SYN_ATTR_WHITESPACE:
      Result := FAttributes[stkSpace];
  else
    Result := nil;
  end;
end;

function TSynScriptSyn.GetEol: Boolean;
begin
  Result := Run = fLineLen + 1;
end;

function TSynScriptSyn.GetRange: Pointer;
begin
  Result := Pointer(FFence);
end;

procedure TSynScriptSyn.SetRange(Value: Pointer);
begin
  FFence := Integer(Value);
end;

procedure TSynScriptSyn.ResetRange;
begin
  FFence := 0;
end;

function TSynScriptSyn.GetTokenAttribute: TSynHighlighterAttributes;
begin
  Result := FAttributes[FKind];
end;

function TSynScriptSyn.GetTokenKind: TSynNativeInt;
begin
  Result := Ord(FKind);
end;

// The first word of a line, also behind "off"
function TSynScriptSyn.IsCommandPosition: Boolean;
var
  S: string;
begin
  S := Trim(Copy(fLineStr, 1, Run));
  Result := (S = '') or SameText(S, 'off');
end;

procedure TSynScriptSyn.Next;

  function At(AIndex: Integer): Char;
  begin
    if AIndex < fLineLen then
      Result := fLine[AIndex]
    else
      Result := #0;
  end;

  function IsWord(C: Char): Boolean;
  begin
    Result := CharInSet(C, ['A' .. 'Z', 'a' .. 'z', '0' .. '9', '_', '-', '.'])
      or (Ord(C) >= $C0);
  end;

var
  S: string;
  First: Boolean;
begin
  fTokenPos := Run;
  if Run >= fLineLen then
  begin
    FKind := stkSpace;
    Inc(Run);
  end
  else if FFence > 0 then
  begin
    // longer text up to the line with the same number of quotes
    FKind := stkString;
    if Trim(fLineStr) = StringOfChar('"', FFence) then
      FFence := 0;
    Run := fLineLen;
  end
  else if CharInSet(At(Run), [' ', #9]) then
  begin
    FKind := stkSpace;
    while CharInSet(At(Run), [' ', #9]) do
      Inc(Run);
  end
  else if At(Run) = '"' then
  begin
    FKind := stkString;
    S := Trim(Copy(fLineStr, Run + 1));
    if (Length(S) >= 3) and (StringReplace(S, '"', '', [rfReplaceAll]) = '')
    then
    begin
      FFence := Length(S);
      Run := fLineLen;
    end
    else
    begin
      Inc(Run);
      while (Run < fLineLen) and ((At(Run) <> '"') or (At(Run + 1) = '"')) do
        Inc(Run, IfThen(At(Run) = '"', 2, 1));
      Run := Min(Run + 1, fLineLen);
    end;
  end
  else if (At(Run) = '#') and IsCommandPosition then
  begin
    FKind := stkComment;
    Run := fLineLen;
  end
  else if IsWord(At(Run)) then
  begin
    First := IsCommandPosition;
    while IsWord(At(Run)) do
      Inc(Run);
    if At(Run) = ':' then
    begin
      FKind := stkParam;
      Inc(Run);
    end
    else if First then
      FKind := stkCommand
    else
      FKind := stkValue;
  end
  else
  begin
    FKind := stkText;
    Inc(Run);
  end;
  inherited;
end;

{ TScriptEdit }

procedure TScriptEdit.CNKeyDown(var Message: TWMKeyDown);
begin
  Message.Result := 1;
  case ShortCut(Message.CharCode, KeyDataToShiftState(Message.KeyData)) of
    scCtrl + Ord('C'), scCtrl + VK_INSERT:
      CopyToClipboard;
    scCtrl + Ord('A'):
      SelectAll;
    scCtrl + Ord('X'), scCtrl + Ord('V'), VK_DELETE, VK_INSERT,
      scShift + VK_DELETE, scShift + VK_INSERT:
      ; // read-only
    scCtrl + VK_UP, scCtrl + VK_DOWN, scCtrl + Ord('Y'):
      Message.Result := 0; // only for the editor, without the main menu
  else
    Message.Result := 0;
    inherited;
  end;
end;

{ TScriptView }

constructor TScriptView.Create(AOwner: TComponent);

  procedure AddItem(const ACaption: string; AOnClick: TNotifyEvent);
  var
    Item: TMenuItem;
  begin
    Item := TMenuItem.Create(Self);
    Item.Caption := ACaption;
    Item.OnClick := AOnClick;
    FEditor.PopupMenu.Items.Add(Item);
  end;

begin
  inherited Create(AOwner);
  BevelOuter := bvNone;
  FPosition := -1;

  FEditor := TScriptEdit.Create(Self);
  FEditor.Parent := Self;
  FEditor.Align := alClient;
  FEditor.ReadOnly := True;
  FEditor.Highlighter := TSynScriptSyn.Create(Self);
  FEditor.Gutter.ShowLineNumbers := True;
  FEditor.RightEdge := 0;
  FEditor.Font.Height := MulDiv(FEditor.Font.Height, GetTextSize, 100);
  FEditor.Gutter.Font.Height := MulDiv(FEditor.Gutter.Font.Height, GetTextSize,
    100);
  FEditor.PopupMenu := TPopupMenu.Create(Self);
  AddItem(stdScriptCopy, CopyClick);
  AddItem(stdScriptSelectAll, SelectAllClick);
  FEditor.OnStatusChange := EditorStatusChange;
  FEditor.OnSpecialLineColors := EditorLineColors;

  // many changes at once lead to only one update
  FTimer := TTimer.Create(Self);
  FTimer.Enabled := False;
  FTimer.Interval := 100;
  FTimer.OnTimer := TimerEvent;
  FTextChanged := True;
end;

procedure TScriptView.CopyClick(Sender: TObject);
begin
  FEditor.CopyToClipboard;
end;

procedure TScriptView.SelectAllClick(Sender: TObject);
begin
  FEditor.SelectAll;
end;

procedure TScriptView.CMVisibleChanged(var Message: TMessage);
begin
  inherited;
  if Visible then
    Changed(True);
end;

procedure TScriptView.Changed(ATextChanged: Boolean);
begin
  FTextChanged := FTextChanged or ATextChanged;
  if Visible and not FUpdating then
    FTimer.Enabled := True;
end;

procedure TScriptView.TimerEvent(Sender: TObject);
begin
  FTimer.Enabled := False;
  if not Visible then
    Exit;
  if FTextChanged then
    UpdateText;
  if FPosition >= 0 then
    ShowCommand(FPosition)
  else if Programhandler.ActiveProgram.Selected <> nil then
    ShowCommand(Programhandler.ActiveProgram.IndexOf
      (Programhandler.ActiveProgram.Selected));
  FEditor.Invalidate;
end;

procedure TScriptView.UpdateText;
var
  S: string;
  Top: Integer;
begin
  FTextChanged := False;
  try
    S := Programhandler.ActiveProgram.GetScriptText
      (Programhandler.ActiveProgram.Filename, FLines);
  except
    on E: Exception do
    begin
      FLines := nil;
      S := '# ' + E.Message;
    end;
  end;
  if S = FEditor.Text then
    Exit;

  FUpdating := True;
  try
    Top := FEditor.TopLine;
    FEditor.Text := S;
    FEditor.TopLine := Top;
  finally
    FUpdating := False;
  end;
end;

procedure TScriptView.ShowCommand(AIndex: Integer);
var
  Line: Integer;
begin
  if not InRange(AIndex, 0, High(FLines)) then
    Exit;
  Line := FLines[AIndex];
  if CommandOfLine(FEditor.CaretY) <> AIndex then
  begin
    FUpdating := True;
    try
      FEditor.CaretXY := BufferCoord(1, Line);
    finally
      FUpdating := False;
    end;
  end;
  if not InRange(Line, FEditor.TopLine, FEditor.TopLine +
    FEditor.LinesInWindow - 1) then
    FEditor.TopLine := Max(1, Line - FEditor.LinesInWindow div 3);
end;

// -1 = the line does not belong to a command
function TScriptView.CommandOfLine(ALine: Integer): Integer;
begin
  Result := High(FLines);
  while (Result >= 0) and (FLines[Result] > ALine) do
    Dec(Result);
end;

procedure TScriptView.EditorStatusChange(Sender: TObject;
  Changes: TSynStatusChanges);
var
  I: Integer;
begin
  if FUpdating or FTextChanged or not(scCaretY in Changes) or
    Programhandler.IsRun or not Assigned(FOnSelectCommand) then
    Exit;
  I := CommandOfLine(FEditor.CaretY);
  if not InRange(I, 0, Programhandler.Count - 1) then
    Exit;
  FUpdating := True;
  try
    FOnSelectCommand(Self, I);
  finally
    FUpdating := False;
  end;
  FEditor.Invalidate;
end;

procedure TScriptView.EditorLineColors(Sender: TObject; Line: TSynNativeInt;
  var Special: Boolean; var FG, BG: TColor);
var
  I: Integer;
begin
  // until the next update the lines do not fit to the commands
  if FTextChanged then
    Exit;
  I := CommandOfLine(Line);
  if not InRange(I, 0, Programhandler.ActiveProgram.Count - 1) then
    Exit;
  // the empty line in front of the next command
  if (FEditor.Lines[Line - 1] = '') and ((I = High(FLines)) or
    (Line = FLines[I + 1] - 1)) and (Line > FLines[I]) then
    Exit;
  FG := clNone;
  if I = FPosition then
    BG := PositionColor
  else if (FPosition < 0) and Programhandler.ActiveProgram.Items[I].Selected
  then
    BG := SelectedColor
  else
    Exit;
  Special := True;
end;

procedure TScriptView.OnBeforeStartProgram;
begin
end;

procedure TScriptView.OnAfterStopProgram;
begin
  FPosition := -1;
  Changed(False);
end;

procedure TScriptView.OnProgramPaused;
begin
end;

procedure TScriptView.OnSetProgramPosition(const ItemIndex: Integer);
begin
  FPosition := ItemIndex;
  Changed(False);
end;

procedure TScriptView.OnSetProgress(const ACaption: string; const ProgressMin,
  ProgressMax, ProgressPosition: Integer);
begin
end;

procedure TScriptView.OnClearItems;
begin
  Changed(True);
end;

procedure TScriptView.OnRefresh;
begin
  Changed(True);
end;

procedure TScriptView.OnAddItem(const ItemIndex: Integer);
begin
  Changed(True);
end;

procedure TScriptView.OnInsertItem(const InsertAt: Integer);
begin
  Changed(True);
end;

procedure TScriptView.OnDeleteItem(const ItemIndex: Integer);
begin
  Changed(True);
end;

procedure TScriptView.OnItemChanged(const ItemIndex: Integer);
begin
  Changed(True);
end;

procedure TScriptView.OnExchangeItem(const Index1, Index2: Integer);
begin
  Changed(True);
end;

procedure TScriptView.OnSelectionChanged(const ItemIndex: Integer);
begin
  Changed(False);
end;

procedure TScriptView.OnNotify(const Notification: Integer;
  const Param: OleVariant);
begin
end;

end.
