(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

MCP server for AI tools over the standard input and output, see
doc/mcp-server.md. Supports the protocol of July 2026, where every request
stands alone, and the older ones, which begin with "initialize".
-----------------------------------------------------------------------------*)

unit msMcpServer;

interface

// Scripts can only be used in these folders. Ends with the standard input
function RunMcpServer(const AFolders: TArray<string>): Integer;

implementation

uses
  System.SysUtils, System.Classes, System.JSON, System.IOUtils, System.StrUtils,
  System.Generics.Collections, System.SyncObjs, Winapi.Windows, msApproval,
  msMcpTools, msMcpRuns, msAtoms;

const
  ModernVersion = '2026-07-28';
  // the first one is offered if the client asks for an unknown version
  OldVersions: array [0 .. 3] of string = ('2025-11-25', '2025-06-18',
    '2025-03-26', '2024-11-05');

  MetaVersion = 'io.modelcontextprotocol/protocolVersion';
  MetaCapabilities = 'io.modelcontextprotocol/clientCapabilities';
  MetaServer = 'io.modelcontextprotocol/serverInfo';
  MetaSubscription = 'io.modelcontextprotocol/subscriptionId';

  ErrParse = -32700;
  ErrRequest = -32600;
  ErrMethod = -32601;
  ErrParams = -32602;
  ErrVersion = -32022;

  MaxLineSize = 16 * 1024 * 1024;
  MaxCalls = 4;
  CallTimeout = 60000;
  // Codex stops waiting after 60 seconds
  MaxWait = 45;

  Instructions = 'Make Studio runs scripts (*.ms) which automate sequences: ' +
    'build, sign, copy, process data, start programs. To write a script, read ' +
    'the guide, look for commands with find_commands and describe_command, ' +
    'save the file yourself and check it with check_script. run_script starts ' +
    'a script after the user has allowed it in a window of Make Studio. ' +
    'Further tools are scripts the user has prepared, prefer them if one fits.';

resourcestring
  stdMcpNoFolder = 'The folder "%s" does not exist';
  stdMcpTimeout = 'The call took longer than %d seconds and was stopped';
  stdMcpNoRun = 'There is no run %d';
  stdMcpRunActive = 'Run %d has not ended yet, only one is possible at the ' +
    'same time. Use get_run or stop_run';
  stdMcpInput = 'The input "%s" must be a text, a number, true, false or a ' +
    'list of these';
  stdMcpCrash = 'The call ended without an answer (exit code %d)';

type
  EProtocolError = class(Exception)
  public
    Code: Integer;
    Data: TJSONObject;
    constructor Create(ACode: Integer; const AMessage: string);
  end;

  TMcpServer = class;

  TCallThread = class(TThread)
  private
    FServer: TMcpServer;
    FId: TJSONValue;
    FIsModern: Boolean;
    FTool: string;
    FRequest: string;
    FCanceled: TEvent;
    function RunTool: TJSONObject;
    function GetToolList(AAnswer: TJSONObject): TJSONObject;
    function RunWorker(const ARequestFile, AAnswerFile: string): string;
  protected
    procedure Execute; override;
  public
    constructor Create(AServer: TMcpServer; AId: TJSONValue;
      AIsModern: Boolean; const ATool, ARequest: string);
    destructor Destroy; override;
  end;

  // Subscription of a newer client
  TListener = class
  public
    Id: TJSONValue;
    IsTools: Boolean; // otherwise nothing which this server could tell
    destructor Destroy; override;
  end;

  // Tells the AI tool when the user has changed the scripts it can use
  TWatchThread = class(TThread)
  private
    FServer: TMcpServer;
  protected
    procedure Execute; override;
  public
    constructor Create(AServer: TMcpServer);
  end;

  TMcpServer = class
  private
    FFolders: TArray<string>;
    FListeners: TObjectList<TListener>;
    FWatch: TWatchThread;
    FIsInitialized: Boolean; // by an older client
    FLock: TCriticalSection;
    FCalls: TObjectList<TCallThread>;
    FSlots: TSemaphore;
    FRuns: TObjectList<TMcpRun>;
    FRunLock: TCriticalSection;
    FEnding: TEvent; // the AI tool has closed the connection
    function StartRun(AArguments: TJSONObject): TMcpRun;
    function FindRun(AArguments: TJSONObject): TMcpRun;
    procedure Send(AMessage: TJSONObject);
    procedure SendResult(AId: TJSONValue; AResult: TJSONObject;
      AIsModern: Boolean);
    procedure SendError(AId: TJSONValue; ACode: Integer;
      const AMessage: string; AData: TJSONObject = nil);
    function CheckVersion(AParams: TJSONObject): Boolean;
    function ToolList(AIsModern: Boolean): TJSONObject;
    function Initialize(AParams: TJSONObject): TJSONObject;
    function Discover: TJSONObject;
    procedure StartCall(AId: TJSONValue; AParams: TJSONObject;
      AIsModern: Boolean);
    // frees AArguments
    procedure AddCall(AId: TJSONValue; AIsModern: Boolean; const ATool: string;
      AArguments: TJSONObject);
    procedure Cancel(AParams: TJSONObject);
    procedure Listen(AId: TJSONValue; AParams: TJSONObject);
    procedure SendNotification(const AMethod: string; ASubscription: TJSONValue;
      AParams: TJSONObject = nil);
    procedure SendToolsChanged;
    procedure EndListeners;
    procedure RemoveFinished;
    procedure Request(AMessage: TJSONObject);
    procedure Line(const ABytes: TBytes);
  public
    constructor Create(const AFolders: TArray<string>);
    destructor Destroy; override;
    procedure Run;
  end;

function ServerInfo: TJSONObject;
var
  Major, Minor, Build: Cardinal;
  Version: string;
begin
  Version := '5.0';
  if GetProductVersion(ParamStr(0), Major, Minor, Build) then
    Version := Format('%d.%d.%d', [Major, Minor, Build]);
  Result := TJSONObject.Create;
  Result.AddPair('name', 'makestudio');
  Result.AddPair('title', 'Make Studio');
  Result.AddPair('version', Version);
end;

function Capabilities: TJSONObject;
var
  Tools: TJSONObject;
begin
  Result := TJSONObject.Create;
  Tools := TJSONObject.Create;
  Result.AddPair('tools', Tools);
  // the user can offer scripts as tools at any time
  Tools.AddPair('listChanged', TJSONBool.Create(True));
end;

{ EProtocolError }

constructor EProtocolError.Create(ACode: Integer; const AMessage: string);
begin
  inherited Create(AMessage);
  Code := ACode;
end;

{ TCallThread }

constructor TCallThread.Create(AServer: TMcpServer; AId: TJSONValue;
  AIsModern: Boolean; const ATool, ARequest: string);
begin
  FServer := AServer;
  FId := AId.Clone as TJSONValue;
  FIsModern := AIsModern;
  FTool := ATool;
  FRequest := ARequest;
  FCanceled := TEvent.Create(nil, True, False, '');
  inherited Create(False);
end;

destructor TCallThread.Destroy;
begin
  FCanceled.SetEvent;
  inherited; // waits for the end
  FCanceled.Free;
  FId.Free;
end;

// Empty = successful
function TCallThread.RunWorker(const ARequestFile, AAnswerFile: string)
  : string;
var
  Security: TSecurityAttributes;
  Startup: TStartupInfo;
  Process: TProcessInformation;
  Limits: TJobObjectExtendedLimitInformation;
  CommandLine: string;
  Null, Job: THandle;
  Handles: array [0 .. 1] of THandle;
  ExitCode, Wait: DWORD;
begin
  Result := '';
  Security := Default (TSecurityAttributes);
  Security.nLength := SizeOf(Security);
  Security.bInheritHandle := True;
  // the answer is a file, so nobody can disturb the protocol
  Null := CreateFile('NUL', GENERIC_READ or GENERIC_WRITE, FILE_SHARE_READ or
    FILE_SHARE_WRITE, @Security, OPEN_EXISTING, 0, 0);
  Job := CreateJobObject(PSecurityAttributes(nil), nil);
  try
    Limits := Default (TJobObjectExtendedLimitInformation);
    Limits.BasicLimitInformation.LimitFlags :=
      JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE;
    SetInformationJobObject(Job, JobObjectExtendedLimitInformation, @Limits,
      SizeOf(Limits));
    Startup := Default (TStartupInfo);
    Startup.cb := SizeOf(Startup);
    Startup.dwFlags := STARTF_USESTDHANDLES;
    Startup.hStdInput := Null;
    Startup.hStdOutput := Null;
    Startup.hStdError := Null;
    CommandLine := Format('"%s" /mcp-worker "%s" "%s"', [ParamStr(0),
      ARequestFile, AAnswerFile]);
    UniqueString(CommandLine);
    if not CreateProcess(PChar(ParamStr(0)), PChar(CommandLine), nil, nil,
      True, CREATE_NO_WINDOW or CREATE_SUSPENDED, nil,
      PChar(FServer.FFolders[0]), Startup, Process) then
      Exit(SysErrorMessage(GetLastError));
    try
      AssignProcessToJobObject(Job, Process.hProcess);
      ResumeThread(Process.hThread);
      Handles[0] := Process.hProcess;
      Handles[1] := FCanceled.Handle;
      Wait := WaitForMultipleObjects(2, @Handles, False, CallTimeout);
      if Wait <> WAIT_OBJECT_0 then
      begin
        TerminateJobObject(Job, 1);
        WaitForSingleObject(Process.hProcess, 5000);
        Exit(Format(stdMcpTimeout, [CallTimeout div 1000]));
      end;
      GetExitCodeProcess(Process.hProcess, ExitCode);
      if not FileExists(AAnswerFile) then
        Result := Format(stdMcpCrash, [ExitCode]);
    finally
      // it ends without its finalization, see RunMcpWorker
      if WaitForSingleObject(Process.hProcess, 0) = WAIT_OBJECT_0 then
        DeleteAtoms(Process.dwProcessId, Process.dwThreadId);
      CloseHandle(Process.hThread);
      CloseHandle(Process.hProcess);
    end;
  finally
    CloseHandle(Job);
    CloseHandle(Null);
  end;
end;

function TCallThread.RunTool: TJSONObject;
var
  Request, Arguments: TJSONObject;
  Run: TMcpRun;
  Seconds, LogFrom: Integer;
begin
  Request := TJSONObject.ParseJSONValue(FRequest) as TJSONObject;
  try
    Arguments := Request.GetValue<TJSONObject>('arguments');
    CheckMcpArguments(FTool, Arguments);
    Seconds := MaxWait;
    LogFrom := 0;
    if FTool = 'run_script' then
    begin
      Run := FServer.StartRun(Arguments);
      Run.Wait(MaxWait * 1000, FCanceled);
      // the user has stopped the AI tool
      if FCanceled.WaitFor(0) = wrSignaled then
        Run.Stop(FServer.FEnding);
    end
    else
    begin
      Run := FServer.FindRun(Arguments);
      if FTool = 'stop_run' then
        Run.Stop(FServer.FEnding)
      else
      begin
        if Arguments.TryGetValue<Integer>('wait', Seconds) then
          if Seconds < 0 then
            Seconds := 0
          else if Seconds > MaxWait then
            Seconds := MaxWait;
        Arguments.TryGetValue<Integer>('log_from', LogFrom);
        Run.Wait(Seconds * 1000, FCanceled);
      end;
    end;
    Result := Run.Describe(LogFrom);
  finally
    Request.Free;
  end;
end;

// AAnswer = nil: the scripts could not be read, the other tools still work
function TCallThread.GetToolList(AAnswer: TJSONObject): TJSONObject;
var
  Tools, Scripts: TJSONArray;
  Tool: TJSONValue;
begin
  Result := FServer.ToolList(FIsModern);
  Tools := Result.GetValue<TJSONArray>('tools');
  if (AAnswer <> nil) and AAnswer.TryGetValue<TJSONArray>('structured',
    Scripts) then
    for Tool in Scripts do
      Tools.AddElement(Tool.Clone as TJSONValue);
end;

procedure TCallThread.Execute;
var
  IsWorker: Boolean;
  Name, Error: string;
  Answer, Result, Block, Run: TJSONObject;
  Content: TJSONArray;
  IsFailed: Boolean;
begin
  // a run can take longer, the other tools must not wait for it
  IsWorker := not IsMcpRunTool(FTool);
  if IsWorker then
    FServer.FSlots.Acquire;
  Answer := nil;
  Name := TPath.Combine(TPath.GetTempPath, 'makestudio-mcp-' +
    TGUID.NewGuid.ToString.Trim(['{', '}']));
  try
    try
      if FCanceled.WaitFor(0) = wrSignaled then
        Exit;
      if IsWorker then
      begin
        TFile.WriteAllBytes(Name + '.in', TEncoding.UTF8.GetBytes(FRequest));
        Error := RunWorker(Name + '.in', Name + '.out');
        if Error = '' then
          Answer := TJSONObject.ParseJSONValue(TFile.ReadAllText(Name + '.out',
            TEncoding.UTF8)) as TJSONObject;
      end
      else
      begin
        Run := RunTool;
        Answer := TJSONObject.Create;
        Answer.AddPair('failed', TJSONBool.Create(False));
        Answer.AddPair('text', Run.ToJSON);
        Answer.AddPair('structured', Run);
      end;
    except
      on E: Exception do
        Error := E.Message;
    end;
    // nobody waits for the answer
    if FCanceled.WaitFor(0) = wrSignaled then
      Exit;
    if FTool = McpScriptToolList then
    begin
      FServer.SendResult(FId, GetToolList(Answer), FIsModern);
      Exit;
    end;

    IsFailed := (Answer = nil) or Answer.GetValue<Boolean>('failed');
    if Answer <> nil then
      Error := Answer.GetValue<string>('text');
    Result := TJSONObject.Create;
    Content := TJSONArray.Create;
    Result.AddPair('content', Content);
    Block := TJSONObject.Create;
    Content.AddElement(Block);
    Block.AddPair('type', 'text');
    Block.AddPair('text', Error);
    if (Answer <> nil) and (Answer.Values['structured'] <> nil) then
      Result.AddPair('structuredContent',
        Answer.Values['structured'].Clone as TJSONValue);
    Result.AddPair('isError', TJSONBool.Create(IsFailed));
    FServer.SendResult(FId, Result, FIsModern);
  finally
    Answer.Free;
    if IsWorker then
    begin
      System.SysUtils.DeleteFile(Name + '.in');
      System.SysUtils.DeleteFile(Name + '.out');
      FServer.FSlots.Release;
    end;
  end;
end;

{ TMcpServer }

constructor TMcpServer.Create(const AFolders: TArray<string>);
begin
  inherited Create;
  FFolders := AFolders;
  FLock := TCriticalSection.Create;
  FCalls := TObjectList<TCallThread>.Create;
  FSlots := TSemaphore.Create(nil, MaxCalls, MaxCalls, '');
  FRuns := TObjectList<TMcpRun>.Create;
  FRunLock := TCriticalSection.Create;
  FEnding := TEvent.Create(nil, True, False, '');
  FListeners := TObjectList<TListener>.Create;
  FWatch := TWatchThread.Create(Self);
end;

destructor TMcpServer.Destroy;
var
  Call: TCallThread;
begin
  FEnding.SetEvent;
  FWatch.Free; // waits for the end
  EndListeners;
  FListeners.Free;
  // all at once, not one after the other
  for Call in FCalls do
    Call.FCanceled.SetEvent;
  FCalls.Free;
  FRuns.Free; // ends a script which still runs
  FRunLock.Free;
  FEnding.Free;
  FSlots.Free;
  FLock.Free;
  inherited;
end;

function TMcpServer.StartRun(AArguments: TJSONObject): TMcpRun;

  function InputText(const AName: string; AValue: TJSONValue): string;
  var
    I: Integer;
  begin
    if AValue is TJSONArray then
    begin
      // an empty entry is a line, too
      Result := '';
      for I := 0 to TJSONArray(AValue).Count - 1 do
        Result := Result + IfThen(I > 0, #13#10) +
          InputText(AName, TJSONArray(AValue).Items[I]);
    end
    else if (AValue is TJSONString) or (AValue is TJSONBool) then
      Result := AValue.Value
    else
      raise Exception.CreateFmt(stdMcpInput, [AName]);
  end;

var
  Path: string;
  Inputs: TJSONObject;
  Pair: TJSONPair;
  Run: TMcpRun;
begin
  Path := GetMcpPath(AArguments.GetValue<string>('path'), FFolders, True);
  Inputs := TJSONObject.Create;
  try
    if AArguments.Values['inputs'] <> nil then
      for Pair in TJSONObject(AArguments.Values['inputs']) do
        Inputs.AddPair(Pair.JsonString.Value,
          InputText(Pair.JsonString.Value, Pair.JsonValue));
    FRunLock.Enter;
    try
      for Run in FRuns do
        if Run.IsRunning then
          raise Exception.CreateFmt(stdMcpRunActive, [Run.Number]);
      Result := TMcpRun.Create(FRuns.Count + 1, Path, ExtractFileDir(Path),
        Inputs);
      FRuns.Add(Result);
    finally
      FRunLock.Leave;
    end;
  finally
    Inputs.Free;
  end;
end;

function TMcpServer.FindRun(AArguments: TJSONObject): TMcpRun;
var
  Number: Integer;
begin
  Number := AArguments.GetValue<Integer>('run');
  FRunLock.Enter;
  try
    if (Number < 1) or (Number > FRuns.Count) then
      raise Exception.CreateFmt(stdMcpNoRun, [Number]);
    Result := FRuns[Number - 1];
  finally
    FRunLock.Leave;
  end;
end;

procedure TMcpServer.Send(AMessage: TJSONObject);
var
  Bytes: TBytes;
  Count: DWORD;
  Position: Integer;
begin
  // ToJSON only writes ASCII characters and no line breaks
  Bytes := TEncoding.UTF8.GetBytes(AMessage.ToJSON + #10);
  FLock.Enter;
  try
    Position := 0;
    while Position < Length(Bytes) do
    begin
      if not WriteFile(GetStdHandle(STD_OUTPUT_HANDLE), Bytes[Position],
        Length(Bytes) - Position, Count, nil) then
        Exit; // the client has ended
      Inc(Position, Count);
    end;
  finally
    FLock.Leave;
  end;
end;

procedure TMcpServer.SendResult(AId: TJSONValue; AResult: TJSONObject;
  AIsModern: Boolean);
var
  Answer, Meta: TJSONObject;
begin
  if AIsModern then
  begin
    AResult.AddPair('resultType', 'complete');
    if not AResult.TryGetValue<TJSONObject>('_meta', Meta) then
    begin
      Meta := TJSONObject.Create;
      AResult.AddPair('_meta', Meta);
    end;
    Meta.AddPair(MetaServer, ServerInfo);
  end;
  Answer := TJSONObject.Create;
  try
    Answer.AddPair('jsonrpc', '2.0');
    Answer.AddPair('id', AId.Clone as TJSONValue);
    Answer.AddPair('result', AResult);
    Send(Answer);
  finally
    Answer.Free;
  end;
end;

procedure TMcpServer.SendError(AId: TJSONValue; ACode: Integer;
  const AMessage: string; AData: TJSONObject);
var
  Answer, Error: TJSONObject;
begin
  Answer := TJSONObject.Create;
  try
    Answer.AddPair('jsonrpc', '2.0');
    if AId <> nil then
      Answer.AddPair('id', AId.Clone as TJSONValue)
    else
      Answer.AddPair('id', TJSONNull.Create);
    Error := TJSONObject.Create;
    Answer.AddPair('error', Error);
    Error.AddPair('code', TJSONNumber.Create(ACode));
    Error.AddPair('message', AMessage);
    if AData <> nil then
      Error.AddPair('data', AData);
    Send(Answer);
  finally
    Answer.Free;
  end;
end;

// True: protocol without "initialize"
function TMcpServer.CheckVersion(AParams: TJSONObject): Boolean;
var
  Meta: TJSONObject;
  Version: TJSONValue;
  E: EProtocolError;
  List: TJSONArray;
begin
  Meta := nil;
  if (AParams <> nil) and (AParams.Values['_meta'] is TJSONObject) then
    Meta := TJSONObject(AParams.Values['_meta']);
  Version := nil;
  if Meta <> nil then
    Version := Meta.Values[MetaVersion];
  if Version = nil then
  begin
    if FIsInitialized then
      Exit(False);
    raise EProtocolError.Create(ErrParams, 'Missing in _meta: ' + MetaVersion);
  end;
  if Version.Value <> ModernVersion then
  begin
    E := EProtocolError.Create(ErrVersion, 'Unsupported protocol version');
    E.Data := TJSONObject.Create;
    List := TJSONArray.Create;
    List.Add(ModernVersion);
    E.Data.AddPair('supported', List);
    E.Data.AddPair('requested', Version.Value);
    raise E;
  end;
  if not(Meta.Values[MetaCapabilities] is TJSONObject) then
    raise EProtocolError.Create(ErrParams, 'Missing in _meta: ' +
      MetaCapabilities);
  Result := True;
end;

function TMcpServer.ToolList(AIsModern: Boolean): TJSONObject;
begin
  Result := TJSONObject.Create;
  Result.AddPair('tools', McpToolList);
  if AIsModern then
  begin
    // a changed script is no tool any more, there is no message about this
    Result.AddPair('ttlMs', TJSONNumber.Create(60000));
    Result.AddPair('cacheScope', 'private');
  end;
end;

function TMcpServer.Discover: TJSONObject;
var
  List: TJSONArray;
begin
  Result := TJSONObject.Create;
  List := TJSONArray.Create;
  Result.AddPair('supportedVersions', List);
  List.Add(ModernVersion);
  Result.AddPair('capabilities', Capabilities);
  Result.AddPair('instructions', Instructions);
  Result.AddPair('ttlMs', TJSONNumber.Create(3600000));
  Result.AddPair('cacheScope', 'public');
end;

function TMcpServer.Initialize(AParams: TJSONObject): TJSONObject;
var
  Version: string;
begin
  Version := '';
  if AParams <> nil then
    AParams.TryGetValue<string>('protocolVersion', Version);
  if not MatchStr(Version, OldVersions) then
    Version := OldVersions[0];
  FIsInitialized := True;
  Result := TJSONObject.Create;
  Result.AddPair('protocolVersion', Version);
  Result.AddPair('capabilities', Capabilities);
  Result.AddPair('serverInfo', ServerInfo);
  Result.AddPair('instructions', Instructions);
end;

procedure TMcpServer.StartCall(AId: TJSONValue; AParams: TJSONObject;
  AIsModern: Boolean);
var
  Tool, Path: string;
  Script: TAllowedScript;
  Arguments, Inputs: TJSONObject;
begin
  if (AParams = nil) or not AParams.TryGetValue<string>('name', Tool) then
    raise EProtocolError.Create(ErrParams, 'Unknown tool: ' + Tool);
  Path := '';
  if not IsMcpTool(Tool) then
  begin
    for Script in ListScriptTools(FFolders) do
      if Script.Tool = Tool then
        Path := Script.Filename;
    if Path = '' then
      raise EProtocolError.Create(ErrParams, 'Unknown tool: ' + Tool);
  end;
  if (AParams.Values['arguments'] <> nil) and
    not(AParams.Values['arguments'] is TJSONObject) then
    raise EProtocolError.Create(ErrParams, 'arguments must be an object');

  if AParams.Values['arguments'] <> nil then
    Arguments := AParams.Values['arguments'].Clone as TJSONObject
  else
    Arguments := TJSONObject.Create;
  if Path <> '' then
  begin
    // the same way as run_script, with the same check of the approval. If the
    // script has changed, Make Studio asks the user again
    Inputs := Arguments;
    Arguments := TJSONObject.Create;
    Arguments.AddPair('path', Path);
    Arguments.AddPair('inputs', Inputs);
    Tool := 'run_script';
  end;
  AddCall(AId, AIsModern, Tool, Arguments);
end;

procedure TMcpServer.AddCall(AId: TJSONValue; AIsModern: Boolean;
  const ATool: string; AArguments: TJSONObject);
var
  Folder: string;
  Call: TJSONObject;
  Folders: TJSONArray;
begin
  Call := TJSONObject.Create;
  try
    Call.AddPair('tool', ATool);
    Call.AddPair('arguments', AArguments);
    Folders := TJSONArray.Create;
    Call.AddPair('folders', Folders);
    for Folder in FFolders do
      Folders.Add(Folder);
    FCalls.Add(TCallThread.Create(Self, AId, AIsModern, ATool, Call.ToJSON));
  finally
    Call.Free;
  end;
end;

procedure TMcpServer.Cancel(AParams: TJSONObject);
var
  I: Integer;
  Call: TCallThread;
  Id: TJSONValue;
begin
  if AParams = nil then
    Exit;
  Id := AParams.Values['requestId'];
  if Id = nil then
    Exit;
  for Call in FCalls do
    if Call.FId.ToJSON = Id.ToJSON then
      Call.FCanceled.SetEvent;
  FLock.Enter;
  try
    for I := FListeners.Count - 1 downto 0 do
      if FListeners[I].Id.ToJSON = Id.ToJSON then
        FListeners.Delete(I);
  finally
    FLock.Leave;
  end;
end;

{ Changes of the tools }

procedure TMcpServer.SendNotification(const AMethod: string;
  ASubscription: TJSONValue; AParams: TJSONObject);
var
  Note, Meta: TJSONObject;
begin
  Note := TJSONObject.Create;
  try
    Note.AddPair('jsonrpc', '2.0');
    Note.AddPair('method', AMethod);
    if ASubscription <> nil then
    begin
      if AParams = nil then
        AParams := TJSONObject.Create;
      Meta := TJSONObject.Create;
      AParams.AddPair('_meta', Meta);
      Meta.AddPair(MetaSubscription, ASubscription.Clone as TJSONValue);
    end;
    if AParams <> nil then
      Note.AddPair('params', AParams);
    Send(Note);
  finally
    Note.Free;
  end;
end;

procedure TMcpServer.Listen(AId: TJSONValue; AParams: TJSONObject);
var
  Wanted, Params, Accepted: TJSONObject;
  Listener: TListener;
  IsTools: Boolean;
begin
  if not(AParams.Values['notifications'] is TJSONObject) then
    raise EProtocolError.Create(ErrParams, 'notifications must be an object');
  Wanted := TJSONObject(AParams.Values['notifications']);
  IsTools := (Wanted.Values['toolsListChanged'] is TJSONBool) and
    TJSONBool(Wanted.Values['toolsListChanged']).AsBoolean;
  Params := TJSONObject.Create;
  Accepted := TJSONObject.Create;
  Params.AddPair('notifications', Accepted);
  if IsTools then
    Accepted.AddPair('toolsListChanged', TJSONBool.Create(True));
  FLock.Enter;
  try
    // before the first message about a change
    SendNotification('notifications/subscriptions/acknowledged', AId, Params);
    Listener := TListener.Create;
    FListeners.Add(Listener);
    Listener.Id := AId.Clone as TJSONValue;
    Listener.IsTools := IsTools;
  finally
    FLock.Leave;
  end;
end;

procedure TMcpServer.SendToolsChanged;
const
  Changed = 'notifications/tools/list_changed';
var
  Listener: TListener;
begin
  FLock.Enter;
  try
    if FIsInitialized then
      SendNotification(Changed, nil);
    for Listener in FListeners do
      if Listener.IsTools then
        SendNotification(Changed, Listener.Id);
  finally
    FLock.Leave;
  end;
end;

procedure TMcpServer.EndListeners;
var
  Listener: TListener;
  Result, Meta: TJSONObject;
begin
  for Listener in FListeners do
  begin
    Result := TJSONObject.Create;
    Meta := TJSONObject.Create;
    Result.AddPair('_meta', Meta);
    Meta.AddPair(MetaSubscription, Listener.Id.Clone as TJSONValue);
    SendResult(Listener.Id, Result, True);
  end;
end;

destructor TListener.Destroy;
begin
  Id.Free;
  inherited;
end;

constructor TWatchThread.Create(AServer: TMcpServer);
begin
  FServer := AServer;
  inherited Create(False);
end;

procedure TWatchThread.Execute;

  function GetTools: string;
  var
    Script: TAllowedScript;
  begin
    Result := '';
    for Script in ListScriptTools(FServer.FFolders) do
      Result := Result + Script.Tool + '|' + Script.Filename + '|' +
        Script.Checksum + #10;
  end;

var
  Tools, S: string;
  Time: TDateTime;
begin
  Time := GetAllowedListTime;
  Tools := GetTools;
  while FServer.FEnding.WaitFor(1000) = wrTimeout do
  begin
    if GetAllowedListTime = Time then
      Continue;
    Time := GetAllowedListTime;
    S := GetTools;
    if S <> Tools then
    begin
      Tools := S;
      FServer.SendToolsChanged;
    end;
  end;
end;

procedure TMcpServer.RemoveFinished;
var
  I: Integer;
begin
  for I := FCalls.Count - 1 downto 0 do
    if FCalls[I].Finished then
      FCalls.Delete(I);
end;

procedure TMcpServer.Request(AMessage: TJSONObject);
var
  Method: string;
  Id: TJSONValue;
  Params: TJSONObject;
  IsModern: Boolean;
begin
  Id := AMessage.Values['id'];
  Params := nil;
  if AMessage.Values['params'] is TJSONObject then
    Params := TJSONObject(AMessage.Values['params']);
  try
    if not(AMessage.Values['method'] is TJSONString) then
    begin
      // an answer: this server does not ask anything
      if (AMessage.Values['result'] <> nil) or
        (AMessage.Values['error'] <> nil) then
        Exit;
      raise EProtocolError.Create(ErrRequest, 'Invalid request');
    end;
    Method := AMessage.Values['method'].Value;
    if Id = nil then
    begin
      if Method = 'notifications/cancelled' then
        Cancel(Params);
      Exit;
    end;
    if not(Id is TJSONString) then
      raise EProtocolError.Create(ErrRequest, 'Invalid id');

    if Method = 'initialize' then
      SendResult(Id, Initialize(Params), False)
    else if Method = 'ping' then
      SendResult(Id, TJSONObject.Create, False)
    else
    begin
      IsModern := CheckVersion(Params);
      if (Method = 'server/discover') and IsModern then
        SendResult(Id, Discover, True)
      else if Method = 'tools/list' then
      begin
        if ListScriptTools(FFolders) = nil then
          SendResult(Id, ToolList(IsModern), IsModern)
        else
          // the scripts are read by another process, plugins are needed
          AddCall(Id, IsModern, McpScriptToolList, TJSONObject.Create);
      end
      else if (Method = 'subscriptions/listen') and IsModern then
        Listen(Id, Params)
      else if Method = 'tools/call' then
        StartCall(Id, Params, IsModern)
      else
        raise EProtocolError.Create(ErrMethod, 'Method not found: ' + Method);
    end;
  except
    on E: EProtocolError do
      SendError(Id, E.Code, E.Message, E.Data);
  end;
end;

procedure TMcpServer.Line(const ABytes: TBytes);
var
  Value: TJSONValue;
begin
  RemoveFinished;
  Value := nil;
  try
    try
      if Trim(TEncoding.UTF8.GetString(ABytes)) = '' then
        Exit;
      Value := TJSONObject.ParseJSONValue(TEncoding.UTF8.GetString(ABytes));
    except
      on E: Exception do
        Value := nil;
    end;
    if Value = nil then
      SendError(nil, ErrParse, 'Parse error')
    else if not(Value is TJSONObject) then
      SendError(nil, ErrRequest, 'Invalid request')
    else
      Request(TJSONObject(Value));
  finally
    Value.Free;
  end;
end;

procedure TMcpServer.Run;
var
  Buffer, Rest: TBytes;
  Count: DWORD;
  I, Start: Integer;
begin
  Rest := nil;
  SetLength(Buffer, 65536);
  while ReadFile(GetStdHandle(STD_INPUT_HANDLE), Buffer[0], Length(Buffer),
    Count, nil) and (Count > 0) do
  begin
    Start := 0;
    for I := 0 to Integer(Count) - 1 do
      if Buffer[I] = 10 then
      begin
        Line(Rest + Copy(Buffer, Start, I - Start));
        Rest := nil;
        Start := I + 1;
      end;
    Rest := Rest + Copy(Buffer, Start, Integer(Count) - Start);
    if Length(Rest) > MaxLineSize then
      Exit;
  end;
end;

function RunMcpServer(const AFolders: TArray<string>): Integer;
var
  Server: TMcpServer;
  Folders: TArray<string>;
  Folder: string;
begin
  Folders := nil;
  for Folder in AFolders do
  begin
    if not DirectoryExists(Folder) then
    begin
      Writeln(ErrOutput, Format(stdMcpNoFolder, [Folder]));
      Exit(1);
    end;
    Folders := Folders + [ExpandFileName(Folder)];
  end;
  if Folders = nil then
    Folders := [GetCurrentDir];
  // otherwise a program which still runs would keep the connection open
  SetHandleInformation(GetStdHandle(STD_INPUT_HANDLE), HANDLE_FLAG_INHERIT, 0);
  SetHandleInformation(GetStdHandle(STD_OUTPUT_HANDLE), HANDLE_FLAG_INHERIT, 0);
  Server := TMcpServer.Create(Folders);
  try
    Server.Run;
  finally
    Server.Free;
  end;
  Result := 0;
end;

end.
