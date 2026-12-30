(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Commands "program", "python" and "powershell": other programs with inputs and
results. Inputs are environment variables with the prefix MS_, results are read
from a JSON file. See doc/script-format.md.
-----------------------------------------------------------------------------*)

unit msExternal;

interface

uses
  System.SysUtils, System.Classes, msErrorHandling, msRun,
  msProcess, msJson;

const
  IDPROGRAM = 'command.program';
  IDPYTHON = 'command.python';
  IDPYTHONFILE = 'command.pythonfile';
  IDPOWERSHELL = 'command.powershell';
  IDPOWERSHELLFILE = 'command.powershellfile';

  // Windows PowerShell 5.1, part of Windows
  WindowsPowerShell = '5';

type
  TExternalLanguage = (elProgram, elPython, elPowerShell);

  TExternalCommand = class(TPairsCommand)
  private
    FFilename: string;
    FLines: TArray<string>; // code, or the arguments of a program
    FVersion: string;
    FOutput: TStringList;
    FLastError: string;
    FFindMessages: Boolean;
    function LinesName: string;
    procedure Prepare(AEnvironment: TProcessEnvironment;
      const ADir, AResultFile, AMessageFile: string);
    function GetProgram(const ADir: string; AEnvironment: TProcessEnvironment;
      out AArguments: TArray<string>): string;
    procedure SaveResults(const AResultFile: string);
  protected
    function GetFirstCount: Integer; override;
    function GetFirstName(AIndex: Integer): string; override;
    function EditItem: WordBool; override; safecall;
    function ExecuteItem: WordBool; override; safecall;
    procedure SetFilename(const Filename: WideString); override; safecall;
    function Get_Caption: WideString; override; safecall;
    function Get_PreviewText: WideString; override; safecall;
    function Get_ParamValues(const ParamName: WideString): WideString;
      override; safecall;
    procedure Set_ParamValues(const ParamName: WideString;
      const Value: WideString); override; safecall;
  public
    constructor CreateBlock(const ACaption: string); override;
    class function Language: TExternalLanguage; virtual;
    // the command contains the code, not the name of a file
    class function IsCode: Boolean; virtual;
    class function DefaultCaption: string;

    property Filename: string read FFilename write FFilename;
    property Lines: TArray<string> read FLines write FLines;
    // Python: at least this version, PowerShell: 5 or 7
    property Version: string read FVersion write FVersion;
    // searches errors and warnings in the output
    property FindMessages: Boolean read FFindMessages write FFindMessages;
  end;

  TExternalCommandClass = class of TExternalCommand;

  TProgramCommand = class(TExternalCommand);

  TPythonFileCommand = class(TExternalCommand)
  public
    class function Language: TExternalLanguage; override;
  end;

  TPythonCommand = class(TPythonFileCommand)
  public
    class function IsCode: Boolean; override;
  end;

  TPowerShellFileCommand = class(TExternalCommand)
  public
    class function Language: TExternalLanguage; override;
  end;

  TPowerShellCommand = class(TPowerShellFileCommand)
  public
    class function IsCode: Boolean; override;
  end;

// Names which can be a variable of the environment, every name only once
procedure CheckExternalNames(const AInputs, AResults: TNamePairs);
function IsPythonVersion(const AVersion: string): Boolean;
procedure LogMessage(const AText: string);

resourcestring
  stdPROGRAMCaption = 'Program';
  stdPYTHONCaption = 'Python';
  stdPYTHONFILECaption = 'Python file';
  stdPOWERSHELLCaption = 'PowerShell';
  stdPOWERSHELLFILECaption = 'PowerShell file';
  stdExternalMessage = 'A line of the file MS_MESSAGES is not a message as ' +
    'JSON: %s';
  stdExternalStarted = 'Program "%s" started...';
  stdExternalPython = 'Python %s (%s)';
  stdExternalPythonFound = '%s (%s)';
  stdErrExternalProgram = 'Program "%s" not found. Batch files and commands ' +
    'of the command prompt need the command "batch"';
  stdErrExternalFile = 'File "%s" not found';
  stdErrExternalExit = '%s (exit code %d)';
  stdErrExternalFailed = 'The program ended with an error';
  stdErrExternalReserved = 'The name "%s" is not possible for an input';
  stdErrExternalResultTwice = 'The result "%s" is given twice';
  stdErrExternalNoFile = 'The program did not write its results to the file ' +
    'in the environment variable MS_RESULTS';
  stdErrExternalJson = 'The results of the program are not a JSON object';
  stdErrExternalResult = 'The program did not return the result "%s"';
  stdErrPythonVersion = 'The Python version "%s" is not valid, for example 3.10';
  stdErrPythonNone = 'Python not found. It can be installed from python.org';
  stdErrPythonOld = 'Python %s or later is needed. Found: %s';
  stdErrPowerShellVersion = 'The PowerShell version must be 5 or 7';
  stdErrPowerShellNone = 'PowerShell 7 not found';

implementation

uses
  System.StrUtils, System.IOUtils, System.JSON, System.Variants,
  System.Generics.Collections, Winapi.Windows, msGlobals, msProgram, msInputs,
  msScriptFormat, msCommandResult, msEditExternal, msApproval, msMessages,
  msMessageParser,
  msLanguage;

const
  stdcFilename = 'Filename';
  stdcVersion = 'Version';
  stdcCodeLine = 'CodeLine';
  stdcArgument = 'Argument';
  stdcCount = 'Count';

  InputPrefix = 'MS_';
  ResultsName = 'RESULTS';
  MessagesName = 'MESSAGES';
  stdcFindMessages = 'FindMessages';
  LanguageName = 'LANGUAGE';
  CodeVariable = 'MAKESTUDIO_CODE';
  FileVariable = 'MAKESTUDIO_FILE';
  StartVariable = 'MAKESTUDIO_START';

  PythonStart = 'import os;exec(compile(os.environ.pop(''' + CodeVariable +
    '''),''<python>'',''exec''))';
  PythonTest = 'import sys;print(sys.version.split()[0]);print(sys.executable)';

  // Windows PowerShell reads a file without a mark as ANSI, and an error of a
  // command would not change the exit code
  PowerShellStart = '. ([ScriptBlock]::Create($env:' + StartVariable + '))';
  PowerShellCode = '$ProgressPreference=''SilentlyContinue'''#10 +
    '$ErrorActionPreference=''Stop'''#10 +
    '[Console]::OutputEncoding=$OutputEncoding=' +
    'New-Object Text.UTF8Encoding $false'#10 +
    'try {'#10 +
    '  $ms_file=[string]$env:' + FileVariable + #10 +
    '  $ms_code=[string]$env:' + CodeVariable + #10 +
    '  Remove-Item Env:' + StartVariable + ',Env:' + CodeVariable + ',Env:' +
    FileVariable + ' -ErrorAction Ignore'#10 +
    '  if($ms_file){$ms_code=[IO.File]::ReadAllText($ms_file)}'#10 +
    '  $ms_tokens=$ms_errors=$null'#10 +
    '  $ms_ast=[Management.Automation.Language.Parser]::ParseInput(' +
    '$ms_code,$ms_file,[ref]$ms_tokens,[ref]$ms_errors)'#10 +
    '  if($ms_errors){throw (''Line {0}: {1}'' -f ' +
    '$ms_errors[0].Extent.StartLineNumber,$ms_errors[0].Message)}'#10 +
    '  $global:LASTEXITCODE=0'#10 +
    '  & $ms_ast.GetScriptBlock()'#10 +
    '  exit $LASTEXITCODE'#10 +
    '} catch {'#10 +
    '  $ms_i=$_.InvocationInfo'#10 +
    '  if($ms_i -and !$ms_errors -and !$ms_i.Line.Contains(''$ms_ast''))' +
    '{[Console]::Error.WriteLine((''{0} Line {1}: {2}'' -f $ms_i.ScriptName,' +
    '$ms_i.ScriptLineNumber,$ms_i.Line.Trim()).Trim())}'#10 +
    '  [Console]::Error.WriteLine(' +
    '($_.Exception.Message -replace ''\s*[\r\n]+\s*'','' ''))'#10 +
    '  exit 1'#10 +
    '}';

type
  TPython = record
    Filename: string;
    Version: string;
  end;

var
  // the search starts programs, so the result is kept
  FoundPythons: TDictionary<string, TPython>;

procedure LogMessage(const AText: string);
begin
  if Assigned(ProgramAddLog) then
    ProgramAddLog(AText);
end;

{ Python }

function IsPythonVersion(const AVersion: string): Boolean;
var
  S: string;
begin
  Result := AVersion <> '';
  for S in AVersion.Split(['.']) do
    Result := Result and (S <> '') and (S.Length < 6) and
      (S.Trim(['0', '1', '2', '3', '4', '5', '6', '7', '8', '9']) = '');
end;

function IsVersionAtLeast(const AVersion, AMinimum: string): Boolean;
var
  Version, Minimum: TArray<string>;
  I, N, Code: Integer;
begin
  Version := AVersion.Split(['.']);
  Minimum := AMinimum.Split(['.']);
  for I := 0 to High(Minimum) do
  begin
    N := 0;
    // "3.15.0rc1" also starts with a number
    if I < Length(Version) then
      Val(Version[I], N, Code);
    if N <> StrToInt(Minimum[I]) then
      Exit(N > StrToInt(Minimum[I]));
  end;
  Result := True;
end;

// The placeholder for the Microsoft Store and an uninstalled version fail
function TestPython(const AFilename, ADir: string;
  const AArguments: TArray<string>; out APython: TPython): Boolean;
var
  Environment: TProcessEnvironment;
  Output: TStringList;
begin
  APython := Default (TPython);
  Output := TStringList.Create;
  Environment := TProcessEnvironment.Create;
  try
    Environment.SetValue('PYTHONUTF8', '1');
    Environment.SetValue('PYTHONIOENCODING', 'utf-8');
    // the launcher must not install anything
    Environment.SetValue('PYTHON_MANAGER_AUTOMATIC_INSTALL', 'false');
    try
      Result := (RunProcess(AFilename, AArguments + ['-c', PythonTest], ADir,
        Environment,
        procedure(const ALine: string; AIsError: Boolean)
        begin
          if not AIsError then
            Output.Add(ALine);
        end) = 0) and (Output.Count >= 2);
    except
      on Exception do
        Result := False; // for example a file which is not a program
    end;
    if Result then
    begin
      APython.Version := Output[Output.Count - 2];
      APython.Filename := Output[Output.Count - 1];
      Result := FileExists(APython.Filename);
    end;
  finally
    Environment.Free;
    Output.Free;
  end;
end;

function FindPython(const ADir, AMinimum: string): TPython;
var
  Python: TPython;
  Filename, Found: string;
  IsFound, HasVenv: Boolean;

  procedure Test(const AFilename: string; const AArguments: TArray<string>);
  begin
    if IsFound or IsProcessCanceled or
      not TestPython(AFilename, ADir, AArguments, Python) then
      Exit;
    IsFound := (AMinimum = '') or IsVersionAtLeast(Python.Version, AMinimum);
    if not IsFound and not Found.Contains(Python.Filename) then
      Found := Found + IfThen(Found <> '', ', ') +
        Format(stdExternalPythonFound, [Python.Version, Python.Filename]);
  end;

begin
  if (AMinimum <> '') and not IsPythonVersion(AMinimum) then
    raise Exception.CreateFmt(stdErrPythonVersion, [AMinimum]);
  IsFound := False;
  Found := '';
  Filename := IncludeTrailingPathDelimiter(ADir) + '.venv\Scripts\python.exe';
  HasVenv := FileExists(Filename);
  // is not kept, the script or the user can create or replace it at any time
  if HasVenv then
  begin
    // before it is asked for its version
    CheckApprovedFile(Filename);
    // its packages are needed, so another Python is no replacement
    Test(Filename, [])
  end
  else
  begin
    if FoundPythons.TryGetValue(AMinimum, Result) and FileExists(Result.Filename)
    then
      Exit;
    for Filename in FindInPath('py.exe') do
      Test(Filename, ['-3']);
    for Filename in FindInPath('python.exe') do
      Test(Filename, []);
  end;
  if not IsFound then
    if Found <> '' then
      raise Exception.CreateFmt(stdErrPythonOld, [AMinimum, Found])
    else
      raise Exception.Create(stdErrPythonNone);
  if not HasVenv then
    FoundPythons.AddOrSetValue(AMinimum, Python);
  Result := Python;
end;

{ PowerShell }

function FindPowerShell(const AVersion: string): string;
var
  Found: TArray<string>;
begin
  if AVersion = WindowsPowerShell then
    Exit(GetSystemFilename(IncludeTrailingPathDelimiter(
      System.SysUtils.GetEnvironmentVariable('SystemRoot')) +
      'System32\WindowsPowerShell\v1.0\powershell.exe'));
  if AVersion <> '7' then
    raise Exception.Create(stdErrPowerShellVersion);

  Found := FindInPath('pwsh.exe');
  if Found <> nil then
    Exit(Found[0]);
  Result := System.SysUtils.GetEnvironmentVariable('ProgramW6432');
  if Result = '' then
    Result := System.SysUtils.GetEnvironmentVariable('ProgramFiles');
  Result := Result + '\PowerShell\7\pwsh.exe';
  if not FileExists(Result) then
    raise Exception.Create(stdErrPowerShellNone);
end;

{ Results }

// The program can use any of the usual character sets, for example the ones of
// Set-Content and Out-File in Windows PowerShell
function ReadResultText(const AFilename: string): string;
var
  Bytes: TBytes;
  Encoding: TEncoding;
  Start: Integer;
begin
  Bytes := TFile.ReadAllBytes(AFilename);
  Encoding := nil;
  Start := TEncoding.GetBufferEncoding(Bytes, Encoding, TEncoding.ANSI);
  if Start = 0 then
    Result := DecodeText(Bytes, CP_ACP)
  else
    Result := Encoding.GetString(Bytes, Start, Length(Bytes) - Start);
end;

// The program writes one JSON object per line:
// {"kind": "warning", "text": "...", "code": "", "file": "", "line": 1}
procedure SaveMessages(const AMessageFile: string);
const
  Kinds: array [TRunMessageKind] of string = ('error', 'warning', 'hint');
var
  S: string;
  Json: TJSONValue;
  Index: Integer;

  function Find(const AName: string): string;
  var
    Pair: TJSONPair;
  begin
    Result := '';
    for Pair in TJSONObject(Json) do
      if SameText(Pair.JsonString.Value, AName) and
        not (Pair.JsonValue is TJSONNull) then
        Result := Pair.JsonValue.Value;
  end;

begin
  if not FileExists(AMessageFile) then
    Exit;
  for S in ReadResultText(AMessageFile).Split([#10]) do
    if Trim(S) <> '' then
    begin
      Json := nil;
      try
        try
          Json := TJSONObject.ParseJSONValue(Trim(S));
        except
          on Exception do
            Json := nil;
        end;
        if (Json is TJSONObject) and (Find('text') <> '') then
        begin
          Index := IndexText(Find('kind'), Kinds);
          if Index < 0 then
            Index := Ord(rmWarning);
          AddRunMessage(TRunMessageKind(Index), Find('text'), Find('code'),
            Find('file'), StrToIntDef(Find('line'), 0));
        end
        else
          AddRunMessage(rmWarning, Format(stdExternalMessage, [Trim(S)]));
      finally
        Json.Free;
      end;
    end;
end;

procedure AddOutputMessage(const ALine: string);
var
  M: TToolMessage;
begin
  if ParseToolMessage(ALine, M) then
    AddRunMessage(TRunMessageKind(M.Kind), M.Text, M.Code, M.Filename, M.Line);
end;

procedure CheckExternalNames(const AInputs, AResults: TNamePairs);
var
  I, J: Integer;
begin
  for I := 0 to High(AInputs) do
  begin
    if not IsName(AInputs[I].Key) then
      raise EInputError.CreateIndex(-1, Format(stdErrInputName,
        [AInputs[I].Key]));
    if MatchText(AInputs[I].Key, [ResultsName, MessagesName]) then
      raise EInputError.CreateIndex(-1, Format(stdErrExternalReserved,
        [AInputs[I].Key]));
    for J := 0 to I - 1 do
      if SameText(AInputs[I].Key, AInputs[J].Key) then
        raise EInputError.CreateIndex(-1, Format(stdErrRunInputTwice,
          [AInputs[I].Key]));
  end;
  for I := 0 to High(AResults) do
  begin
    if not IsName(AResults[I].Value) then
      raise EInputError.CreateIndex(-1, Format(stdErrInputName,
        [AResults[I].Value]));
    for J := 0 to I - 1 do
      if SameText(AResults[I].Key, AResults[J].Key) then
        raise EInputError.CreateIndex(-1, Format(stdErrExternalResultTwice,
          [AResults[I].Key]));
  end;
end;

{ TExternalCommand }

constructor TExternalCommand.CreateBlock(const ACaption: string);
begin
  inherited;
  if Language = elPowerShell then
    FVersion := WindowsPowerShell;
end;

class function TExternalCommand.Language: TExternalLanguage;
begin
  Result := elProgram;
end;

class function TExternalCommand.IsCode: Boolean;
begin
  Result := False;
end;

class function TExternalCommand.DefaultCaption: string;
begin
  case Language of
    elPython:
      Result := IfThen(IsCode, stdPYTHONCaption, stdPYTHONFILECaption);
    elPowerShell:
      Result := IfThen(IsCode, stdPOWERSHELLCaption, stdPOWERSHELLFILECaption);
  else
    Result := stdPROGRAMCaption;
  end;
end;

function TExternalCommand.EditItem: WordBool;
begin
  Result := DlgEditExternal(Self);
end;

procedure TExternalCommand.Prepare(AEnvironment: TProcessEnvironment;
  const ADir, AResultFile, AMessageFile: string);
var
  P: TNamePair;
begin
  // for messages of the program. An input with this name is more important
  AEnvironment.SetValue(InputPrefix + LanguageName, GetProgramLanguage);
  // a program which was started by another one only gets its own inputs
  for P in Inputs do
    AEnvironment.SetValue(InputPrefix + P.Key,
      VarhandlerRef.ReplaceVarsInString(P.Value));
  AEnvironment.SetValue(InputPrefix + ResultsName, AResultFile);
  AEnvironment.SetValue(InputPrefix + MessagesName, AMessageFile);
  // also for a Python which is started by another program
  AEnvironment.SetValue('PYTHONUTF8', '1');
  AEnvironment.SetValue('PYTHONIOENCODING', 'utf-8');
  AEnvironment.SetValue('PYTHONUNBUFFERED', '1');
  // the log does not show colors
  AEnvironment.SetValue('NO_COLOR', '1');
end;

function TExternalCommand.GetProgram(const ADir: string;
  AEnvironment: TProcessEnvironment; out AArguments: TArray<string>): string;
var
  Name, S: string;
  Python: TPython;
begin
  AArguments := nil;
  Name := '';
  if not IsCode then
  begin
    Name := VarhandlerRef.ReplaceVarsInString(FFilename);
    if Language <> elProgram then
    begin
      if (Name <> '') and not TPath.IsPathRooted(Name) then
        Name := IncludeTrailingPathDelimiter(ADir) + Name;
      if not FileExists(Name) then
        raise Exception.CreateFmt(stdErrExternalFile, [Name]);
      Name := ExpandFileName(Name);
      CheckApprovedFile(Name);
    end;
  end;

  case Language of
    elPython:
      begin
        Python := FindPython(ADir,
          Trim(VarhandlerRef.ReplaceVarsInString(FVersion)));
        Result := Python.Filename;
        LogMessage(Format(stdExternalPython, [Python.Version, Result]));
        if IsCode then
        begin
          AEnvironment.SetValue(CodeVariable, string.Join(#10, FLines));
          AArguments := ['-c', PythonStart];
        end
        else
          AArguments := [Name];
      end;
    elPowerShell:
      begin
        Result := FindPowerShell(FVersion);
        if FVersion = WindowsPowerShell then
          // PowerShell 7 passes on its own modules, which do not work here
          AEnvironment.Remove('PSModulePath');
        AEnvironment.SetValue(StartVariable, PowerShellCode);
        if IsCode then
          AEnvironment.SetValue(CodeVariable, string.Join(#10, FLines))
        else
          AEnvironment.SetValue(FileVariable, Name);
        AArguments := ['-NoLogo', '-NoProfile', '-NonInteractive',
          '-ExecutionPolicy', 'Bypass', '-Command', PowerShellStart];
      end;
  else
    Result := FindProgram(Name, ADir);
    if Result = '' then
      raise Exception.CreateFmt(stdErrExternalProgram, [Name]);
    CheckApprovedFile(Result);
    for S in FLines do
      AArguments := AArguments + [VarhandlerRef.ReplaceVarsInString(S)];
  end;
end;

procedure TExternalCommand.SaveResults(const AResultFile: string);
var
  Json: TJSONValue;
  Values: TArray<TJsonItem>;
  Pair, Found: TJSONPair;
  I: Integer;
begin
  if Results = nil then
    Exit;
  if not FileExists(AResultFile) then
    raise Exception.Create(stdErrExternalNoFile);
  Json := TJSONObject.ParseJSONValue(ReadResultText(AResultFile));
  try
    if not (Json is TJSONObject) then
      raise Exception.Create(stdErrExternalJson);
    // all or nothing, like "run"
    for I := 0 to High(Results) do
    begin
      Found := nil;
      for Pair in TJSONObject(Json) do
        if (Pair.JsonString.Value = Results[I].Key) or (Found = nil) and
          SameText(Pair.JsonString.Value, Results[I].Key) then
          Found := Pair;
      if Found = nil then
        raise Exception.CreateFmt(stdErrExternalResult, [Results[I].Key]);
      Values := Values + [GetJsonItem(Found.JsonValue)];
    end;
  finally
    Json.Free;
  end;
  for I := 0 to High(Results) do
  begin
    VarhandlerRef.SetItem(Results[I].Value, Values[I]);
    LogMessage(Format(stdRunResult, [Results[I].Key, Results[I].Value,
      VarToStr(Values[I].Value)]));
  end;
end;

function TExternalCommand.ExecuteItem: WordBool;
var
  Environment: TProcessEnvironment;
  Dir, ResultFile, MessageFile, Filename: string;
  Arguments: TArray<string>;
  ExitCode: Integer;
begin
  CheckExternalNames(Inputs, Results);
  Dir := VarToStr(VarhandlerRef.GetVar(stdcActiveScriptDir));
  if Dir = '' then
    Dir := GetCurrentDir; // the script is not saved yet
  ResultFile := TPath.Combine(TPath.GetTempPath, 'makestudio-' +
    TPath.GetGUIDFileName + '.json');
  MessageFile := ChangeFileExt(ResultFile, '.messages');

  FLastError := '';
  FOutput := TStringList.Create;
  Environment := TProcessEnvironment.Create;
  try
    Prepare(Environment, Dir, ResultFile, MessageFile);
    Filename := GetProgram(Dir, Environment, Arguments);
    if Language <> elPython then
      LogMessage(Format(stdExternalStarted, [Filename]));
    ExitCode := RunProcess(Filename, Arguments, Dir, Environment,
      procedure(const ALine: string; AIsError: Boolean)
      begin
        LogMessage(ALine);
        if FFindMessages then
          AddOutputMessage(ALine);
        if not AIsError then
          FOutput.Add(ALine)
        else if Trim(ALine) <> '' then
          FLastError := Trim(ALine);
      end);
    SaveMessages(MessageFile);
    if IsProcessCanceled then
      Exit(True); // the script stops anyway

    Result := ExitCode = 0;
    if Result then
    begin
      SaveResults(ResultFile);
      if CommandResultWanted then
      begin
        while (FOutput.Count > 0) and (Trim(FOutput[FOutput.Count - 1]) = '') do
          FOutput.Delete(FOutput.Count - 1);
        SetCommandResult(string.Join(sLineBreak, FOutput.ToStringArray));
      end;
    end
    else
    begin
      if FLastError = '' then
        FLastError := stdErrExternalFailed;
      SetCommandError(ExitCode, FLastError);
      LogMessage(Format(stdErrExternalExit, [FLastError, ExitCode]));
    end;
  finally
    Environment.Free;
    FreeAndNil(FOutput);
    if FileExists(ResultFile) then
      System.SysUtils.DeleteFile(ResultFile);
    if FileExists(MessageFile) then
      System.SysUtils.DeleteFile(MessageFile);
  end;
end;

// A file from the Explorer
procedure TExternalCommand.SetFilename(const Filename: WideString);
begin
  FFilename := Filename;
end;

function TExternalCommand.Get_Caption: WideString;
begin
  Result := DefaultCaption;
  if not IsCode then
    Result := Result + ' - <' + FFilename + '>';
end;

function TExternalCommand.Get_PreviewText: WideString;
const
  MaxLines = 10;
var
  S: string;
  I: Integer;
begin
  S := '';
  for I := 0 to High(FLines) do
    if I < MaxLines then
      S := S + FLines[I] + sLineBreak
    else
    begin
      S := S + '...' + sLineBreak;
      Break;
    end;
  Result := S + inherited Get_PreviewText;
end;

function TExternalCommand.LinesName: string;
begin
  Result := IfThen(IsCode, stdcCodeLine, stdcArgument);
end;

// File name, number of lines, lines, version. Not all commands have all of them
function TExternalCommand.GetFirstCount: Integer;
begin
  Result := 0;
  if not IsCode then
    Inc(Result);
  if IsCode or (Language = elProgram) then
    Inc(Result, Length(FLines) + 1);
  if Language <> elProgram then
    Inc(Result);
  if FFindMessages then
    Inc(Result);
end;

function TExternalCommand.GetFirstName(AIndex: Integer): string;
begin
  if not IsCode then
  begin
    if AIndex = 0 then
      Exit(stdcFilename);
    Dec(AIndex);
  end;
  if IsCode or (Language = elProgram) then
  begin
    if AIndex = 0 then
      Exit(LinesName + stdcCount);
    if AIndex <= Length(FLines) then
      Exit(LinesName + IntToStr(AIndex));
    Dec(AIndex, Length(FLines) + 1);
  end;
  if (AIndex = 0) and (Language <> elProgram) then
    Exit(stdcVersion);
  Result := stdcFindMessages;
end;

function TExternalCommand.Get_ParamValues(const ParamName: WideString)
  : WideString;
var
  I: Integer;
begin
  if SameText(ParamName, stdcFilename) then
    Exit(FFilename);
  if SameText(ParamName, stdcVersion) then
    Exit(FVersion);
  if SameText(ParamName, stdcFindMessages) then
    Exit(IfThen(FFindMessages, '1', '0'));
  if SameText(ParamName, LinesName + stdcCount) then
    Exit(IntToStr(Length(FLines)));
  if StartsText(LinesName, ParamName) then
  begin
    I := StrToIntDef(Copy(ParamName, Length(LinesName) + 1), 0);
    if (I > 0) and (I <= Length(FLines)) then
      Exit(FLines[I - 1]);
  end;
  Result := inherited Get_ParamValues(ParamName);
end;

procedure TExternalCommand.Set_ParamValues(const ParamName,
  Value: WideString);
var
  I: Integer;
begin
  if SameText(ParamName, stdcFilename) then
    FFilename := Value
  else if SameText(ParamName, stdcVersion) then
    FVersion := Trim(Value)
  else if SameText(ParamName, stdcFindMessages) then
    FFindMessages := StrToBoolDef(Value, False)
  else if SameText(ParamName, LinesName + stdcCount) then
    SetLength(FLines, Abs(StrToIntDef(Value, 0)))
  else if StartsText(LinesName, ParamName) then
  begin
    I := StrToIntDef(Copy(ParamName, Length(LinesName) + 1), 0);
    if (I > 0) and (I <= Length(FLines)) then
      FLines[I - 1] := Value;
  end
  else
    inherited Set_ParamValues(ParamName, Value);
end;

{ Languages }

class function TPythonFileCommand.Language: TExternalLanguage;
begin
  Result := elPython;
end;

class function TPythonCommand.IsCode: Boolean;
begin
  Result := True;
end;

class function TPowerShellFileCommand.Language: TExternalLanguage;
begin
  Result := elPowerShell;
end;

class function TPowerShellCommand.IsCode: Boolean;
begin
  Result := True;
end;

initialization

FoundPythons := TDictionary<string, TPython>.Create;

finalization

FoundPythons.Free;

end.
