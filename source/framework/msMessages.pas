(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

The errors, warnings and hints of a run. The commands report them themselves
(IJApplication6.AddMessage), and every failed command adds an error. The log
window, the console, /result and the MCP server show this list.
-----------------------------------------------------------------------------*)

unit msMessages;

interface

uses
  msErrorHandling;

type
  // the same order as EMessageKind of the type library
  TRunMessageKind = (rmError, rmWarning, rmHint);

  TRunMessage = record
    Kind: TRunMessageKind;
    Text: string;
    Code: string; // of the tool, for example E2003
    SourceFile: string; // the file which causes the message
    SourceLine: Integer; // 0 = not known
    Command: string;
    Script: string;
    Line: Integer; // command in Script, starting with 1
    FileLine: Integer; // line of the text if the script cannot be read
    MainLine: Integer; // command in the program which was started
    IsHandled: Boolean; // error: the program continued
    LogLine: Integer; // line of the log window, starting with 0
    Number: Integer; // in the order of the run, also counts lost ones
    ErrorId: Integer; // the TProgramError to which it belongs, 0 = none
    // C:\Folder\Unit1.pas(12): E2003 text
    function SourceText(AWithFolder: Boolean = True): string;
  end;

  // The command to which the messages belong
  TMessageContext = record
    Command: string;
    Script: string;
    Line: Integer;
    MainLine: Integer;
    First: Integer; // its messages have at least this number
  end;

const
  // a compiler can report many thousand hints
  MaxRunMessages = 2000;

var
  // a new or changed message, -1 = all are deleted
  OnRunMessage: procedure(AIndex: Integer) = nil;
  GetLogLineCount: function: Integer = nil;
  MessageContext: TMessageContext;

procedure ClearRunMessages;
procedure AddRunMessage(AKind: TRunMessageKind; const AText: string;
  const ACode: string = ''; const ASourceFile: string = '';
  ASourceLine: Integer = 0);
// Adds the error of a failed command, if the command did not report one itself
// since the number AFirst
procedure AddErrorMessage(var AError: TProgramError; AFirst: Integer);
// Did the program continue after this error?
procedure SetErrorHandled(const AError: TProgramError; AHandled: Boolean);

// The log was cleared during the run
procedure ForgetLogLines;
function RunMessageCount: Integer;
// The number of the next message
function NextRunMessage: Integer;
function RunMessage(AIndex: Integer): TRunMessage;
// All of the run, also those which are not stored any more
function RunMessageTotal(AKind: TRunMessageKind): Integer;
function HasOpenError: Boolean;

implementation

uses
  System.SysUtils, System.Generics.Collections, msSecrets;

var
  Messages: TList<TRunMessage>;
  Totals: array [TRunMessageKind] of Integer;
  // not reset by a new run: an old TProgramError must not match its messages
  LastNumber: Integer = 0;
  LastErrorId: Integer = 0;

function TRunMessage.SourceText(AWithFolder: Boolean): string;
var
  Name: string;
begin
  Name := SourceFile;
  if not AWithFolder then
    Name := ExtractFileName(Name);
  Result := Text;
  if Code <> '' then
    Result := Code + ' ' + Result;
  if SourceFile <> '' then
    if SourceLine > 0 then
      Result := Format('%s(%d): %s', [Name, SourceLine, Result])
    else
      Result := Name + ': ' + Result;
end;

procedure Changed(AIndex: Integer);
begin
  if Assigned(OnRunMessage) then
    OnRunMessage(AIndex);
end;

procedure ClearRunMessages;
begin
  Messages.Clear;
  FillChar(Totals, SizeOf(Totals), 0);
  MessageContext := Default (TMessageContext);
  Changed(-1);
end;

procedure Add(AMessage: TRunMessage; AFirst: Integer);
var
  I: Integer;
begin
  AMessage.Text := MaskSecrets(Trim(AMessage.Text));
  AMessage.Code := MaskSecrets(Trim(AMessage.Code));
  AMessage.SourceFile := MaskSecrets(Trim(AMessage.SourceFile));
  AMessage.Command := MaskSecrets(AMessage.Command);
  // some tools repeat all messages at the end
  for I := Messages.Count - 1 downto 0 do
  begin
    if Messages[I].Number < AFirst then
      Break;
    if (Messages[I].Kind = AMessage.Kind) and
      (Messages[I].SourceLine = AMessage.SourceLine) and
      (Messages[I].Line = AMessage.Line) and
      (Messages[I].Text = AMessage.Text) and
      (Messages[I].Code = AMessage.Code) and
      (Messages[I].SourceFile = AMessage.SourceFile) and
      (Messages[I].Script = AMessage.Script) then
      Exit;
  end;
  Inc(Totals[AMessage.Kind]);
  Inc(LastNumber);
  AMessage.Number := LastNumber;
  if (Messages.Count >= MaxRunMessages) and (AMessage.Kind <> rmError) then
    Exit;
  if Assigned(GetLogLineCount) then
    AMessage.LogLine := GetLogLineCount - 1;
  // the newest error is the reason if the program stops: it is always kept
  if Messages.Count >= 2 * MaxRunMessages then
    Messages[Messages.Count - 1] := AMessage
  else
    Messages.Add(AMessage);
  Changed(Messages.Count - 1);
end;

procedure AddRunMessage(AKind: TRunMessageKind; const AText: string;
  const ACode: string; const ASourceFile: string; ASourceLine: Integer);
var
  M: TRunMessage;
begin
  if (Trim(AText) = '') and (Trim(ACode) = '') then
    Exit;
  M := Default (TRunMessage);
  M.Kind := AKind;
  M.Text := AText;
  M.Code := ACode;
  M.SourceFile := ASourceFile;
  M.SourceLine := ASourceLine;
  M.Command := MessageContext.Command;
  M.Script := MessageContext.Script;
  M.Line := MessageContext.Line;
  M.MainLine := MessageContext.MainLine;
  Add(M, MessageContext.First);
end;

procedure AddErrorMessage(var AError: TProgramError; AFirst: Integer);
var
  M: TRunMessage;
  I: Integer;
  IsReported: Boolean;
begin
  // an error of a script which was called, or the same error again
  if AError.MessageId > 0 then
    Exit;
  Inc(LastErrorId);
  AError.MessageId := LastErrorId;
  IsReported := False;
  for I := Messages.Count - 1 downto 0 do
  begin
    if Messages[I].Number < AFirst then
      Break;
    // others belong to an error which was handled in between
    if (Messages[I].Kind = rmError) and (Messages[I].ErrorId = 0) then
    begin
      M := Messages[I];
      M.ErrorId := AError.MessageId;
      Messages[I] := M;
      IsReported := True;
    end;
  end;
  if IsReported then
    Exit;
  M := Default (TRunMessage);
  M.Kind := rmError;
  M.Text := AError.Message;
  M.Command := AError.Command;
  M.Script := AError.Filename;
  M.Line := AError.Line;
  M.FileLine := AError.FileLine;
  M.MainLine := MessageContext.MainLine;
  if M.MainLine = 0 then
    M.MainLine := AError.Line;
  M.ErrorId := AError.MessageId;
  Add(M, NextRunMessage);
end;

procedure SetErrorHandled(const AError: TProgramError; AHandled: Boolean);
var
  M: TRunMessage;
  I: Integer;
begin
  if AError.MessageId = 0 then
    Exit;
  for I := 0 to Messages.Count - 1 do
    if (Messages[I].ErrorId = AError.MessageId) and
      (Messages[I].IsHandled <> AHandled) then
    begin
      M := Messages[I];
      M.IsHandled := AHandled;
      Messages[I] := M;
      Changed(I);
    end;
end;

procedure ForgetLogLines;
var
  M: TRunMessage;
  I: Integer;
begin
  for I := 0 to Messages.Count - 1 do
  begin
    M := Messages[I];
    M.LogLine := -1;
    Messages[I] := M;
  end;
end;

function RunMessageCount: Integer;
begin
  Result := Messages.Count;
end;

function NextRunMessage: Integer;
begin
  Result := LastNumber + 1;
end;

function RunMessage(AIndex: Integer): TRunMessage;
begin
  Result := Messages[AIndex];
end;

function RunMessageTotal(AKind: TRunMessageKind): Integer;
begin
  Result := Totals[AKind];
end;

function HasOpenError: Boolean;
var
  M: TRunMessage;
begin
  Result := False;
  for M in Messages do
    if (M.Kind = rmError) and not M.IsHandled then
      Exit(True);
end;

initialization

Messages := TList<TRunMessage>.Create;

finalization

Messages.Free;

end.
