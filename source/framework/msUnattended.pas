(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Runs without a user, "ms <file> /unattended": message boxes of commands and
plugins are closed, and the command which has opened them fails.
See doc/schedule.md.
-----------------------------------------------------------------------------*)

unit msUnattended;

interface

uses
  System.SysUtils;

const
  // plugins and other programs can read it, the value is 1
  UnattendedVariable = 'MS_UNATTENDED';

// AOnEnd is called in another thread, before the process is ended because a
// message box cannot be closed
procedure StartUnattended(const AOnEnd: TProc<string>);
// Message boxes since the last call, empty if there were none
function TakeWindowError: string;

implementation

uses
  System.Classes, System.SyncObjs, System.StrUtils, Winapi.Windows,
  Winapi.Messages, Winapi.CommCtrl, msAtoms;

resourcestring
  stdWindowError = 'Nobody is there to answer this message: %s';
  stdWindowStuck = 'A message box cannot be closed, the run was ended: %s';

const
  Interval = 200;
  MaxTries = 50; // 10 seconds

type
  TWindowWatcher = class(TThread)
  private
    FOnEnd: TProc<string>;
    FWindow: HWND;
    FTries: Integer;
    FText: string;
    procedure Check;
  protected
    procedure Execute; override;
  end;

var
  Lock: TCriticalSection;
  Texts: string;
  Watcher: TWindowWatcher;

function GetText(AWindow: HWND): string;
var
  Buffer: array [0 .. 2047] of Char;
  Count: DWORD_PTR;
begin
  // the thread of the window could be busy
  Buffer[0] := #0;
  if SendMessageTimeout(AWindow, WM_GETTEXT, Length(Buffer), LPARAM(@Buffer),
    SMTO_ABORTIFHUNG, 1000, @Count) = 0 then
    Exit('');
  Buffer[High(Buffer)] := #0;
  Result := string(PChar(@Buffer)).Trim;
end;

function GetClass(AWindow: HWND): string;
var
  Buffer: array [0 .. 255] of Char;
begin
  SetString(Result, Buffer, GetClassName(AWindow, Buffer, Length(Buffer)));
end;

function FindChildText(AWindow: HWND; AData: LPARAM): BOOL; stdcall;
var
  S: string;
begin
  Result := True;
  if not SameText(GetClass(AWindow), 'Static') then
    Exit;
  S := GetText(AWindow);
  if S <> '' then
    PString(AData)^ := PString(AData)^ + ': ' + S;
end;

// Other windows can be a progress, they are not touched
function FindMessage(AWindow: HWND; AData: LPARAM): BOOL; stdcall;
var
  Process: DWORD;
begin
  Result := True;
  GetWindowThreadProcessId(AWindow, Process);
  if (Process = GetCurrentProcessId) and IsWindowVisible(AWindow) and
    MatchStr(GetClass(AWindow), ['#32770', 'TMessageForm']) then
  begin
    PHandle(AData)^ := AWindow;
    Result := False;
  end;
end;

procedure TWindowWatcher.Execute;
begin
  while not Terminated do
  begin
    Sleep(Interval);
    Check;
  end;
end;

procedure TWindowWatcher.Check;
const
  // never "yes", "retry" or "ignore"
  Buttons: array [0 .. 4] of Integer = (IDCANCEL, IDNO, IDABORT, IDCLOSE, IDOK);
var
  Window: HWND;
  Button: Integer;
begin
  Window := 0;
  EnumWindows(@FindMessage, LPARAM(@Window));
  if Window = 0 then
  begin
    FWindow := 0;
    Exit;
  end;

  if Window <> FWindow then
  begin
    FWindow := Window;
    FTries := 0;
    FText := '"' + GetText(Window) + '"';
    EnumChildWindows(Window, @FindChildText, LPARAM(@FText));
    Lock.Enter;
    try
      Texts := Texts + IfThen(Texts <> '', ', ') + FText;
    finally
      Lock.Leave;
    end;
  end;

  Inc(FTries);
  if FTries = 1 then
    PostMessage(Window, WM_CLOSE, 0, 0)
  else if FTries < MaxTries then
  begin
    Button := Buttons[(FTries - 2) mod Length(Buttons)];
    if GetDlgItem(Window, Button) <> 0 then
      PostMessage(Window, WM_COMMAND, Button, 0)
    else
      PostMessage(Window, TDM_CLICK_BUTTON, Button, 0);
  end
  else
  begin
    FOnEnd(Format(stdWindowStuck, [FText]));
    DeleteAtoms(GetCurrentProcessId, MainThreadID);
    TerminateProcess(GetCurrentProcess, 1);
  end;
end;

procedure StartUnattended(const AOnEnd: TProc<string>);
begin
  SetEnvironmentVariable(UnattendedVariable, '1');
  // no window of Windows after a crash or for a missing drive, also not in
  // the programs which are started
  SetErrorMode(SEM_FAILCRITICALERRORS or SEM_NOGPFAULTERRORBOX or
    SEM_NOOPENFILEERRORBOX);
  Watcher := TWindowWatcher.Create(True);
  Watcher.FOnEnd := AOnEnd;
  Watcher.Start;
end;

function TakeWindowError: string;
begin
  if Watcher = nil then
    Exit('');
  Lock.Enter;
  try
    Result := Texts;
    Texts := '';
  finally
    Lock.Leave;
  end;
  if Result <> '' then
    Result := Format(stdWindowError, [Result]);
end;

initialization

Lock := TCriticalSection.Create;

finalization

Watcher.Free; // waits for the thread
Lock.Free;

end.
