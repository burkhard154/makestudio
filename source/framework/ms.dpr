(* -----------------------------------------------------------------------------
  The contents of this file are subject to the Mozilla Public License
  Version 1.1 (the "License"); you may not use this file except in compliance
  with the License. You may obtain a copy of the License at
  http://www.mozilla.org/MPL/MPL-1.1.html

  Software distributed under the License is distributed on an "AS IS" basis,
  WITHOUT WARRANTY OF ANY KIND, either expressed or implied. See the License for
  the specific language governing rights and limitations under the License.

  The Original Code is: DMak.dpr

  The Initial Devoloper of the original DMAK-Code is:
  Burkhard Schranz (burkhard.schranz@optimeas.de)
  Code move to JEDI VCS:
  Burkhard Schranz (burkhard.schranz@optimeas.de)
  Uwe Schuster (jedivcs@bitcommander.de)

  Componentes and used code which is used in this code are explictly stated to
  be copyright of the respective author(s).

  Last Modified: see History

  Known Issues:
  ToDo:
  - create forms on demand (USc: Done)
  - translate to english
  - contains still a lot Exit's which should be changed into begin end
  - merge/remove FormatMessage(FORMAT_MESSAGE_FROM_SYSTEM, ... implementations
  -----------------------------------------------------------------------------

  Unit history:

  2003/11/22  BSchranz  - 1st Migrationstep from DMAK code to MakeStudio
  2003/11/28  USchuster - rebuild dpr from DMAK
  2003/12/05  USchuster - re-formatted
  - fixed #bf012 (create forms on demand)
  - changed Application Title
  2005/01/02  BSchranz  - Migration to MakeStudio with external plugins
  2005/02/02  USchuster - minor style cleaning

  ----------------------------------------------------------------------------- *)

program jmak;

{$APPTYPE CONSOLE}
{$DEFINE CONSOLE}
{$R 'msmanifest.res' 'msmanifest.rc'}
{$R makestudio.tlb}
{$I jedi.inc}
{$I jvcl.inc}
{$IFDEF VCL}
fdsa
{$ENDIF}
  uses SysUtils, Classes, IOUtils, JSON, msProgram, msGlobals, msUtils, msResources, msScriptFormat, msDescribe, msSecrets, msSecretConsole, msAiConsole, msExtensionConsole, msPluginConsole, msMcpTools, msMcpServer, msMcpRun, msUnattended, msScheduledRun, msScheduleConsole, msApproval, DateUtils, JclAnsiStrings, makestudio_TLB;

var
  stGlobalLog: TStringList;
  InputValues: TStringList;
  ResultFile: string;
  ParamError: string;
  IsUnattended: Boolean;
  LogFilename: string;
  LogFile: TFileStream;
  Approved: string;

  // Console Output
procedure ConsoleAddLog(S: string);
var
  Bytes: TBytes;
begin
  S := MaskSecrets(S);
  Writeln(StrAnsiToOem(S));
  if LogFile <> nil then
  begin
    Bytes := TEncoding.UTF8.GetBytes(S + sLineBreak);
    LogFile.WriteBuffer(Bytes, Length(Bytes));
  end;
  stGlobalLog.Add(S)
end;

procedure ConsoleAddLogStrings(sl: TStringList);
var
  i: Integer;
begin
  for i := 0 to sl.Count - 1 do
    ConsoleAddLog(sl[i]);
end;

procedure ConsoleClearLog;
begin
  stGlobalLog.Clear;
end;

// :Stores the Logbook with date and time and filename in then Appdata folder
procedure ConsoleSaveLogAuto;
var
  S: string;
  Y, M, D, H, min, sec, msec: Word;
begin
  DecodeDateTime(Now, Y, M, D, H, min, sec, msec);

  if Programhandler.Filename <> '' then
    S := ChangeFileExt(ExtractFileName(Programhandler.Filename), '') + ' ';
  S := S + Format('%d_%d_%d (%d_%d_%d).txt', [Y, M, D, H, min, sec]);

  S := GetJAppDataFolder + S;
  try
    stGlobalLog.SaveToFile(S);
  except
    On E: Exception do
      Writeln(StrAnsiToOem(MaskSecrets(E.Message)));
  end
end;

procedure ConsoleSaveLog(Filename: String);
begin
  try
    stGlobalLog.SaveToFile(Filename);
  except
    On E: Exception do
      Writeln(StrAnsiToOem(MaskSecrets(E.Message)));
  end
end;

procedure NoLog(S: string);
begin
end;

procedure NoLogStrings(sl: TStringList);
begin
end;

// Parameters behind the name of the script: NAME=value, /result <file>,
// /inputs <file>, /log <file>, /unattended, /approved <checksum>
procedure AddInput(const AName, AValue: string);
begin
  if InputValues.IndexOfName(AName) >= 0 then
  begin
    if ParamError = '' then
      ParamError := Format('The input "%s" is given twice', [AName]);
  end
  else
    InputValues.Add(AName + '=' + AValue);
end;

// JSON with "NAME": "value", for values which are not possible on a command
// line, for example with quotes or several lines
procedure ReadInputFile(const AFilename: string);
var
  Json: TJSONValue;
  Pair: TJSONPair;
begin
  Json := nil;
  try
    try
      Json := TJSONObject.ParseJSONValue(TFile.ReadAllText(AFilename,
        TEncoding.UTF8));
    except
      on E: Exception do
      begin
        ParamError := E.Message;
        Exit;
      end;
    end;
    if not(Json is TJSONObject) then
    begin
      ParamError := Format('The file "%s" must contain a JSON object with the ' +
        'inputs', [AFilename]);
      Exit;
    end;
    for Pair in TJSONObject(Json) do
      if (Pair.JsonString.Value = '') or Pair.JsonString.Value.Contains('=') or
        (Pair.JsonValue is TJSONObject) or (Pair.JsonValue is TJSONArray) or
        (Pair.JsonValue is TJSONNull) then
      begin
        if ParamError = '' then
          ParamError := Format('The value of "%s" in "%s" is not possible',
            [Pair.JsonString.Value, AFilename]);
      end
      else
        AddInput(Pair.JsonString.Value, Pair.JsonValue.Value);
  finally
    Json.Free;
  end;
end;

procedure ReadParams;
var
  i: Integer;
  S: string;
begin
  i := 2;
  while i <= ParamCount do
  begin
    S := ParamStr(i);
    if SameText(S, '/result') and (i < ParamCount) and (ResultFile = '') then
    begin
      Inc(i);
      // commands can change the current folder
      ResultFile := ExpandFileName(ParamStr(i));
    end
    else if SameText(S, '/log') and (i < ParamCount) and (LogFilename = '') then
    begin
      Inc(i);
      LogFilename := ExpandFileName(ParamStr(i));
    end
    else if SameText(S, '/inputs') and (i < ParamCount) then
    begin
      Inc(i);
      if ParamError = '' then
        ReadInputFile(ExpandFileName(ParamStr(i)));
    end
    else if SameText(S, '/unattended') then
      IsUnattended := True
    else if SameText(S, ApprovedParam) and (i < ParamCount) and (Approved = '')
    then
    begin
      Inc(i);
      Approved := ParamStr(i);
    end
    else if ParamError <> '' then
      // the first error is enough, but /result may follow
    else if (Pos('=', S) < 2) or S.StartsWith('/') then
      ParamError := Format('Unexpected parameter "%s"', [S])
    else
      AddInput(Copy(S, 1, Pos('=', S) - 1), Copy(S, Pos('=', S) + 1, MaxInt));
    Inc(i);
  end;
  // the file of the last run must not be taken for the result of this one
  if (ResultFile <> '') and FileExists(ResultFile) and
    not SysUtils.DeleteFile(ResultFile) then
    raise Exception.CreateFmt('The file "%s" cannot be written', [ResultFile]);
end;

procedure SaveResult(const AText: string);
begin
  if ResultFile <> '' then
    SaveScriptText(AText + sLineBreak, ResultFile);
end;

// The run is ended because a message box cannot be closed
procedure SaveUnattendedError(AMessage: string);
begin
  ConsoleAddLog(AMessage);
  SaveResult(DescribeRun(nil, False, AMessage));
end;

// The files are locked until the end, nobody can change them during the run
procedure CheckApproved(const AFilename: string; out AFiles: TScriptFiles);
begin
  AFiles := nil;
  if Approved = '' then
    Exit;
  AFiles := TScriptFiles.Create(ExpandFileName(AFilename));
  if not SameText(AFiles.Checksum, Approved) then
    raise Exception.Create('The script or one of its files was changed after ' +
      'the approval. Check it and add the schedule again');
  SetApprovedFiles(AFiles);
end;

// Returns False if the program could not be loaded or was stopped by an error
function RunProgram(AFilename, AInputDir: string): Boolean;
var
  Files: TScriptFiles;
  S: string;
begin
  try
    CheckApproved(AFilename, Files);
  except
    on E: Exception do
    begin
      SaveUnattendedError(E.Message);
      Files.Free;
      Exit(False);
    end;
  end;
  InitGlobals(mkCommandLine);
  try
    InitializeApplication;
    Programhandler.InputValues.Assign(InputValues);
    Programhandler.InputDir := AInputDir;
    Result := Programhandler.LoadFromFile(AFilename) and Programhandler.Execute;
    SaveResult(DescribeRun(Programhandler, Result));
    S := DescribeMessages;
    if S <> '' then
      ConsoleAddLog(sLineBreak + S);
    FinalizeApplication;
  finally
    FreeGlobals;
    SetApprovedFiles(nil);
    Files.Free;
  end;
end;

function CheckProgram(AFilename: string): Boolean;
begin
  InitGlobals(mkCommandLine);
  try
    InitializeApplication;
    Result := Programhandler.LoadFromFile(AFilename) and
      Programhandler.CheckSyntax;
    if Result then
      Writeln('No errors')
    else
      Writeln(StrAnsiToOem(DescribeError(Programhandler)));
    FinalizeApplication;
  finally
    FreeGlobals;
  end;
end;

function FolderParams: TArray<string>;
var
  i: Integer;
begin
  Result := nil;
  for i := 2 to ParamCount do
    Result := Result + [ParamStr(i)];
end;

begin
  try
    // Git Bash changes /mcp to a path. Only the protocol may be written
    if SameText(ParamStr(1), '/mcp') or SameText(ParamStr(1), '-mcp') then
    begin
      ExitCode := RunMcpServer(FolderParams);
      Exit;
    end;

    // started by the server for every call
    if SameText(ParamStr(1), '/mcp-worker') and (ParamCount = 3) then
    begin
      _AddLog := NoLog;
      _AddLogStrings := NoLogStrings;
      ProgramAddLog := NoLog;
      RunMcpWorker(ParamStr(2), ParamStr(3));
      Exit;
    end;

    if SameText(ParamStr(1), '/mcp-run') and (ParamCount = 2) then
    begin
      RunMcpScript(ParamStr(2));
      Exit;
    end;

    if SameText(ParamStr(1), '/describe') and (ParamCount = 2) then
    begin
      // only JSON, so other programs can read the output
      try
        Writeln(DescribeScript(ParamStr(2)));
      except
        on E: Exception do
        begin
          ExitCode := 1;
          Writeln(ErrOutput, StrAnsiToOem(E.Message));
        end;
      end;
      Exit;
    end;

    if SameText(ParamStr(1), '/secret') then
    begin
      ExitCode := RunSecretCommand;
      Exit;
    end;

    if SameText(ParamStr(1), '/ai') then
    begin
      ExitCode := RunAiCommand;
      Exit;
    end;

    if SameText(ParamStr(1), '/schedule') then
    begin
      ExitCode := RunScheduleCommand;
      Exit;
    end;

    if SameText(ParamStr(1), '/extension') or SameText(ParamStr(1), '/plugin')
    then
    begin
      _AddLog := NoLog;
      _AddLogStrings := NoLogStrings;
      ProgramAddLog := NoLog;
      if SameText(ParamStr(1), '/plugin') then
        ExitCode := RunPluginCommand
      else
        ExitCode := RunExtensionCommand;
      Exit;
    end;

    Writeln('JEDI VCS make util (Project JEDI (www.delphi-jedi.org))');
    Writeln;
    if SameText(ParamStr(1), '/check') and (ParamCount = 2) then
    begin
      _AddLog := NoLog;
      _AddLogStrings := NoLogStrings;
      ProgramAddLog := NoLog;
      if not CheckProgram(ParamStr(2)) then
        ExitCode := 1;
    end
    else if SameText(ParamStr(1), '/convert') and (ParamCount = 3) then
    begin
      ConvertScriptFile(ParamStr(2), ParamStr(3));
      Writeln(ParamStr(3));
    end
    else if (ParamCount > 0) and not ParamStr(1).StartsWith('/') then
    begin
      stGlobalLog := TStringList.Create;
      InputValues := TStringList.Create;
      try
        ReadParams;
        if ParamError <> '' then
        begin
          SaveResult(DescribeRun(nil, False, ParamError));
          raise Exception.Create(ParamError);
        end;
        if LogFilename <> '' then
          LogFile := TFileStream.Create(LogFilename, fmCreate or
            fmShareDenyWrite);
        if IsUnattended then
          StartUnattended(SaveUnattendedError);

        _AddLog := ConsoleAddLog;
        _AddLogStrings := ConsoleAddLogStrings;
        _ClearLog := ConsoleClearLog;
        _SaveLogAuto := ConsoleSaveLogAuto;
        _SaveLog := ConsoleSaveLog;
        ProgramAddLog := ConsoleAddLog;
        ProgramClearLog := ConsoleClearLog;

        AddLog(stdCmdLineCopyright);
        AddLog('');
        AddLog(stdCmdLoadedPlugins);

        if not RunProgram(ParamStr(1), GetCurrentDir) then
          ExitCode := 1;
      finally
        InputValues.Free;
        FreeAndNil(LogFile);
        stGlobalLog.Free;
      end;
    end
    else
    begin
      Writeln('Usage:');
      Writeln('ms <file.jmk | file.ms> [NAME=value ...] [/result <file.json>]');
      Writeln('   [/inputs <file.json>] [/log <file.txt>]');
      Writeln('   [/unattended]    nobody answers questions');
      Writeln('ms /describe <file>    inputs, results and passwords as JSON');
      Writeln('ms /check <file>       check the syntax without running');
      Writeln('ms /convert <file.jmk> <file.ms>');
      Writeln('ms /secret set <name> [/user <user name>]    store a password');
      Writeln('ms /secret delete <name>');
      Writeln('ms /secret list');
      Writeln('ms /ai    AI services for ai.ask and ai.extract');
      Writeln('ms /extension new <folder> [/python]    create an extension');
      Writeln('ms /extension check <folder | name>');
      Writeln('ms /extension list');
      Writeln('ms /extension search [<text>]    extensions of the catalog');
      Writeln('ms /extension install <name>');
      Writeln('ms /extension update [<name>]');
      Writeln('ms /extension remove <name>');
      Writeln('ms /extension catalog [<address> | <folder> | default]');
      Writeln('ms /plugin list    plugins (DLLs)');
      Writeln('ms /plugin commands <plugin> [<file>]    draft of the names for scripts');
      Writeln('ms /schedule    start scripts at certain times');
      Writeln('ms /mcp [<folder> ...]    server for AI tools');
      Writeln('Exit code: 0 = successful, 1 = error');
      ExitCode := 1;
    end;
  except
    on E: Exception do
    begin
      ExitCode := 1;
      if not(E is EAbort) then
        Writeln('[', E.ClassName, '] ', MaskSecrets(E.Message));
    end;
  end;

end.
