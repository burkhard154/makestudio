(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Command line "ms /secret": stores, lists and deletes passwords
-----------------------------------------------------------------------------*)

unit msSecretConsole;

interface

// Evaluates the parameters. Returns the exit code
function RunSecretCommand: Integer;
// Hidden input, or the first line of another program or of a file
function ReadPassword(const APrompt: string; ARepeat: Boolean = False): string;

implementation

uses
  Winapi.Windows, System.SysUtils, System.Classes, JclAnsiStrings, msSecrets;

resourcestring
  stdSecretEnter = 'Password for "%s": ';
  stdSecretRepeat = 'Repeat the password: ';
  stdSecretDifferent = 'The passwords are different, nothing was stored';
  stdSecretStored = 'The password "%s" is stored';
  stdSecretDeleted = 'The password "%s" is deleted';
  stdSecretMissing = 'There is no password "%s"';
  stdSecretNone = 'No passwords are stored';
  stdSecretParameters = 'Wrong parameters. Never write the password itself ' +
    'on the command line, "ms /secret set <name>" asks for it';

var
  InputHandle: THandle;
  ConsoleMode: DWORD;

// Ctrl+C: otherwise the input stays invisible in some consoles
function RestoreConsole(ACtrlType: DWORD): BOOL; stdcall;
begin
  SetConsoleMode(InputHandle, ConsoleMode);
  Result := False;
end;

function ReadHidden(const APrompt: string): string;
var
  Buffer: array [0 .. 4095] of WideChar;
  Count: DWORD;
begin
  Write(StrAnsiToOem(AnsiString(APrompt)));
  Flush(Output);
  Win32Check(SetConsoleMode(InputHandle, (ConsoleMode or ENABLE_LINE_INPUT or
    ENABLE_PROCESSED_INPUT) and not ENABLE_ECHO_INPUT));
  SetConsoleCtrlHandler(@RestoreConsole, True);
  try
    Win32Check(ReadConsoleW(InputHandle, @Buffer, Length(Buffer), Count, nil));
  finally
    SetConsoleCtrlHandler(@RestoreConsole, False);
    SetConsoleMode(InputHandle, ConsoleMode);
    Writeln;
  end;
  SetString(Result, Buffer, Count);
  FillChar(Buffer, SizeOf(Buffer), 0);
  Result := Result.TrimRight([#13, #10]);
end;

// First line of another program or of a file
function ReadPipe: string;
var
  Bytes: TBytes;
  B: Byte;
  Encoding: TEncoding;
begin
  Bytes := nil;
  while FileRead(InputHandle, B, 1) = 1 do
  begin
    if B = 10 then
      Break;
    Bytes := Bytes + [B];
  end;
  if (Length(Bytes) >= 3) and (Bytes[0] = $EF) and (Bytes[1] = $BB) and
    (Bytes[2] = $BF) then
    Delete(Bytes, 0, 3);
  if Bytes = nil then
    Exit('');
  // PowerShell writes UTF-8, the command prompt the OEM character set
  Encoding := TUTF8Encoding.Create(CP_UTF8, MB_ERR_INVALID_CHARS, 0);
  try
    try
      Result := Encoding.GetString(Bytes);
    except
      on EEncodingError do
        Result := '';
    end;
  finally
    Encoding.Free;
  end;
  if Result = '' then
  begin
    Encoding := TEncoding.GetEncoding(GetOEMCP);
    try
      Result := Encoding.GetString(Bytes);
    finally
      Encoding.Free;
    end;
  end;
  Result := Result.TrimRight([#13]);
end;

function ReadPassword(const APrompt: string; ARepeat: Boolean): string;
begin
  InputHandle := GetStdHandle(STD_INPUT_HANDLE);
  if not GetConsoleMode(InputHandle, ConsoleMode) then
    Exit(ReadPipe);
  Result := ReadHidden(APrompt);
  if ARepeat and (Result <> '') and (ReadHidden(stdSecretRepeat) <> Result) then
    raise Exception.Create(stdSecretDifferent);
end;

function RunSecretCommand: Integer;

  procedure Print(const AText: string);
  begin
    Writeln(StrAnsiToOem(AnsiString(AText)));
  end;

var
  Command, Name, User: string;
  Names: TArray<string>;
begin
  Result := 0;
  Command := ParamStr(2);
  Name := ParamStr(3);
  if SameText(Command, 'set') and ((ParamCount = 3) or (ParamCount = 5) and
    SameText(ParamStr(4), '/user')) then
  begin
    CheckSecretName(Name);
    User := ParamStr(5);
    WriteSecret(Name, User, ReadPassword(Format(stdSecretEnter, [Name]), True));
    Print(Format(stdSecretStored, [Name]));
  end
  else if SameText(Command, 'delete') and (ParamCount = 3) then
  begin
    if DeleteSecret(Name) then
      Print(Format(stdSecretDeleted, [Name]))
    else
    begin
      Print(Format(stdSecretMissing, [Name]));
      Result := 1;
    end;
  end
  else if SameText(Command, 'list') and (ParamCount = 2) then
  begin
    Names := ListSecrets;
    if Names = nil then
      Print(stdSecretNone);
    for Name in Names do
      Print(Name);
  end
  else
  begin
    Print(stdSecretParameters);
    Result := 1;
  end;
end;

end.
