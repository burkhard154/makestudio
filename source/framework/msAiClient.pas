(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

One request to an AI service: Messages API of Claude, or Chat Completions of
OpenAI and compatible services. The main thread keeps processing messages, so
the user can stop the script.
-----------------------------------------------------------------------------*)

unit msAiClient;

interface

uses
  System.SysUtils, System.JSON, msAiServices, msAiFiles;

type
  TAiRequest = record
    Service: TAiService;
    Key: string;
    Model: string;
    System: string; // rules for the AI
    Text: string;
    Attached: TAiFile;
    Schema: TJSONObject; // nil = the answer is text
    Timeout: Integer; // seconds for everything, also for further attempts
    Canceled: TFunc<Boolean>; // nil: when the script is stopped
  end;

  TAiAnswer = record
    Text: string;
    Model: string; // which one answered
    InputTokens: Int64;
    OutputTokens: Int64;
  end;

  // The user has stopped the script
  EAiCanceled = class(EAiError);

// Only returns complete answers, everything else is an exception.
// ABefore is called before every attempt and can prevent it with an exception,
// ALog: why it takes longer
function AskAi(const ARequest: TAiRequest; const ABefore: TProc;
  const ALog: TProc<string>): TAiAnswer;

resourcestring
  stdAiRetry = '%s. Next attempt in %d s...';
  stdErrAiConnection = 'The AI service "%s" cannot be reached: %s';
  stdErrAiTimeout = 'The AI service "%s" did not answer within %d s';
  stdErrAiStatus = 'The AI service "%s" reports an error (%d): %s';
  stdErrAiStream = 'The AI service "%s" reports an error: %s';
  stdErrAiAccess = 'The AI service "%s" does not accept the key (%d): %s';
  stdErrAiFormat = 'The answer of the AI service "%s" cannot be read. Is the ' +
    'address correct?';
  stdErrAiIncomplete = 'The answer of the AI service "%s" ended too early';
  stdErrAiLength = 'The answer of the AI is too long and was cut off';
  stdErrAiInput = 'The text is too long for the model';
  stdErrAiRefused = 'The AI refused the request: %s';
  stdErrAiNoReason = 'no reason given';
  stdErrAiSchema = 'The answer of the AI does not match "fields:"';
  stdErrAiStopped = 'The AI did not finish the answer: %s';
  stdErrAiEmpty = 'The answer of the AI is empty';

implementation

uses
  Winapi.Windows, System.Classes, System.StrUtils, System.Math,
  System.Net.HttpClient, System.Net.URLClient, System.NetEncoding,
  Vcl.Forms, msProcess,
  msSecrets;

const
  ClaudeVersion = '2026-10-21';
  // another model of the provider answers if the first one refuses by mistake
  ClaudeFallbackBeta = 'server-side-fallback-2026-07-01';
  FallbackModels: array [0 .. 4] of string = ('claude-opus-5',
    'claude-fable-5', 'claude-mythos-5-', 'claude-sonnet-5-5',
    'claude-sonnet-5-6');
  // includes the thinking of the model. Unused ones cost nothing
  ClaudeMaxTokens = 64000;

  MaxAnswerSize = 50 * 1024 * 1024;
  ConnectTimeout = 15000;
  MaxAttempts = 5;

type
  // Can be repeated
  EAiBusy = class(EAiError)
  public
    Wait: Integer; // seconds the service asks for, 0 = not known
  end;

  TRequestThread = class(TThread)
  private
    FClient: THTTPClient;
    FRequest: IHTTPRequest;
    FSource, FTarget: TMemoryStream;
    procedure ReceiveData(const Sender: TObject; AContentLength,
      AReadCount: Int64; var AAbort: Boolean);
  protected
    procedure Execute; override;
  public
    Status: Integer;
    RetryAfter: string;
    Error: string;
    constructor Create(const AAddress, ABody: string;
      const AHeaders: TNetHeaders; ATimeout: Integer);
    destructor Destroy; override;
    procedure Cancel;
    function GetText: string;
  end;

{ TRequestThread }

constructor TRequestThread.Create(const AAddress, ABody: string;
  const AHeaders: TNetHeaders; ATimeout: Integer);
var
  Bytes: TBytes;
  Header: TNetHeader;
begin
  inherited Create(True);
  FSource := TMemoryStream.Create;
  FTarget := TMemoryStream.Create;
  Bytes := TEncoding.UTF8.GetBytes(ABody);
  FSource.WriteBuffer(Bytes, Length(Bytes));
  FSource.Position := 0;

  FClient := THTTPClient.Create;
  FClient.UserAgent := 'MakeStudio';
  FClient.ConnectionTimeout := Min(ConnectTimeout, ATimeout);
  FClient.SendTimeout := ATimeout;
  FClient.ResponseTimeout := ATimeout;
  // text and key are only for this address
  FClient.HandleRedirects := False;
  FClient.AllowCookies := False;
  FClient.OnReceiveData := ReceiveData;
  FRequest := FClient.GetRequest('POST', AAddress);
  FRequest.SourceStream := FSource;
  for Header in AHeaders do
    FRequest.AddHeader(Header.Name, Header.Value);
end;

destructor TRequestThread.Destroy;
begin
  inherited; // waits for the thread
  FRequest := nil;
  FClient.Free;
  FSource.Free;
  FTarget.Free;
end;

procedure TRequestThread.ReceiveData(const Sender: TObject; AContentLength,
  AReadCount: Int64; var AAbort: Boolean);
begin
  AAbort := AReadCount > MaxAnswerSize;
end;

procedure TRequestThread.Execute;
var
  Response: IHTTPResponse;
begin
  try
    Response := FClient.Execute(FRequest, FTarget);
    if FRequest.IsCancelled then
      Exit;
    Status := Response.StatusCode;
    RetryAfter := Response.HeaderValue['retry-after'];
  except
    on E: Exception do
      Error := E.Message;
  end;
end;

// Ends the waiting of the thread
procedure TRequestThread.Cancel;
begin
  FRequest.Cancel;
end;

function TRequestThread.GetText: string;
var
  Bytes: TBytes;
begin
  SetLength(Bytes, FTarget.Size);
  if Bytes <> nil then
    Move(FTarget.Memory^, Bytes[0], Length(Bytes));
  Result := DecodeText(Bytes, CP_ACP);
end;

{ Request }

function CreateMessage(const ARole, AText: string): TJSONObject;
begin
  Result := TJSONObject.Create;
  Result.AddPair('role', ARole);
  Result.AddPair('content', AText);
end;

// The file comes before the text, as the services recommend
function CreateUserMessage(const ARequest: TAiRequest): TJSONObject;
var
  Content: TJSONArray;
  Part, Source: TJSONObject;
  Data: string;
begin
  if not ARequest.Attached.IsAttached then
    Exit(CreateMessage('user', ARequest.Text));

  Data := TNetEncoding.Base64String.EncodeBytesToString
    (ARequest.Attached.Data);
  Part := TJSONObject.Create;
  Source := TJSONObject.Create;
  if ARequest.Service.Kind = akClaude then
  begin
    Part.AddPair('type', IfThen(ARequest.Attached.IsPdf, 'document',
      'image'));
    Source.AddPair('type', 'base64');
    Source.AddPair('media_type', ARequest.Attached.MediaType);
    Source.AddPair('data', Data);
    Part.AddPair('source', Source);
  end
  else
  begin
    Data := 'data:' + ARequest.Attached.MediaType + ';base64,' + Data;
    if ARequest.Attached.IsPdf then
    begin
      Part.AddPair('type', 'file');
      // the real name could say something the service need not know
      Source.AddPair('filename', 'document.pdf');
      Source.AddPair('file_data', Data);
      Part.AddPair('file', Source);
    end
    else
    begin
      Part.AddPair('type', 'image_url');
      Source.AddPair('url', Data);
      Part.AddPair('image_url', Source);
    end;
  end;
  Content := TJSONArray.Create;
  Content.AddElement(Part);
  Part := TJSONObject.Create;
  Part.AddPair('type', 'text');
  Part.AddPair('text', ARequest.Text);
  Content.AddElement(Part);
  Result := TJSONObject.Create;
  Result.AddPair('role', 'user');
  Result.AddPair('content', Content);
end;

function HasFallback(const AModel: string): Boolean;
var
  S: string;
begin
  Result := False;
  for S in FallbackModels do
    Result := Result or StartsText(S, AModel);
end;

function CreateBody(const ARequest: TAiRequest): string;
var
  Body, Format, Schema: TJSONObject;
  Messages: TJSONArray;
begin
  Body := TJSONObject.Create;
  try
    Body.AddPair('model', ARequest.Model);
    Messages := TJSONArray.Create;
    Format := nil;
    if ARequest.Schema <> nil then
    begin
      Format := TJSONObject.Create;
      Format.AddPair('type', 'json_schema');
    end;
    if ARequest.Service.Kind = akClaude then
    begin
      Body.AddPair('max_tokens', TJSONNumber.Create(ClaudeMaxTokens));
      // otherwise a long answer could reach a time limit on the way
      Body.AddPair('stream', TJSONBool.Create(True));
      if HasFallback(ARequest.Model) then
        Body.AddPair('fallbacks', 'default');
      Body.AddPair('system', ARequest.System);
      if Format <> nil then
      begin
        Format.AddPair('schema', ARequest.Schema.Clone as TJSONObject);
        Body.AddPair('output_config', TJSONObject.Create.AddPair('format',
          Format));
      end;
    end
    else
    begin
      Messages.AddElement(CreateMessage('system', ARequest.System));
      if Format <> nil then
      begin
        Schema := TJSONObject.Create;
        Schema.AddPair('name', 'result');
        Schema.AddPair('strict', TJSONBool.Create(True));
        Schema.AddPair('schema', ARequest.Schema.Clone as TJSONObject);
        Format.AddPair('json_schema', Schema);
        Body.AddPair('response_format', Format);
      end;
    end;
    Messages.AddElement(CreateUserMessage(ARequest));
    Body.AddPair('messages', Messages);
    Result := Body.ToJSON;
  finally
    Body.Free;
  end;
end;

function GetHeaders(const ARequest: TAiRequest): TNetHeaders;
begin
  Result := [TNetHeader.Create('Content-Type', 'application/json')];
  if ARequest.Service.Kind = akClaude then
  begin
    Result := Result + [TNetHeader.Create('anthropic-version', ClaudeVersion),
      TNetHeader.Create('x-api-key', ARequest.Key)];
    if HasFallback(ARequest.Model) then
      Result := Result + [TNetHeader.Create('anthropic-beta',
        ClaudeFallbackBeta)];
  end
  else if ARequest.Key <> '' then
    Result := Result + [TNetHeader.Create('Authorization',
      'Bearer ' + ARequest.Key)];
end;

function GetAddress(const AService: TAiService): string;
begin
  Result := AService.Address + IfThen(AService.Kind = akClaude,
    '/v1/messages', '/chat/completions');
end;

{ Answer }

// Texts of the service are shown in one line
function CleanText(const AText: string): string;
var
  C: Char;
begin
  Result := '';
  for C in Copy(AText, 1, 500) do
    if (C < ' ') or ((C >= #127) and (C < #160)) then
      Result := Result + ' '
    else
      Result := Result + C;
  Result := MaskSecrets(Trim(Result));
end;

function GetText(AValue: TJSONValue; const APath: string): string;
var
  Value: TJSONValue;
begin
  Result := '';
  if AValue <> nil then
  begin
    Value := AValue.FindValue(APath);
    if (Value <> nil) and (Value.ClassType = TJSONString) then
      Result := Value.Value;
  end;
end;

// Unchanged if it is not there
procedure GetNumber(AValue: TJSONValue; const APath: string;
  var ANumber: Int64);
var
  Value: TJSONValue;
begin
  if AValue = nil then
    Exit;
  Value := AValue.FindValue(APath);
  if Value is TJSONNumber then
    ANumber := StrToInt64Def(Value.Value, ANumber);
end;

function ParseObject(const AText: string): TJSONObject;
var
  Value: TJSONValue;
begin
  Value := TJSONObject.ParseJSONValue(AText);
  if Value is TJSONObject then
    Exit(TJSONObject(Value));
  Value.Free;
  Result := nil;
end;

// {"error": {"message": "..."}}, {"error": "..."} or {"message": "..."}
function ErrorText(const AText: string; out AType: string): string;
var
  Json: TJSONObject;
begin
  Json := ParseObject(AText);
  try
    AType := GetText(Json, 'error.code');
    if AType = '' then
      AType := GetText(Json, 'error.type');
    Result := GetText(Json, 'error.message');
    if Result = '' then
      Result := GetText(Json, 'error');
    if Result = '' then
      Result := GetText(Json, 'message');
    if (Result = '') and (Json = nil) and not AText.Contains('<') then
      Result := AText;
    Result := CleanText(Result);
  finally
    Json.Free;
  end;
end;

procedure RaiseStatus(const ARequest: TAiRequest; AStatus: Integer;
  const AText, ARetryAfter: string);
var
  Text, ErrorType: string;
  Busy: EAiBusy;
begin
  Text := ErrorText(AText, ErrorType);
  if Text = '' then
    Text := stdErrAiNoReason;
  if (AStatus = 401) or (AStatus = 403) then
    raise EAiError.CreateFmt(stdErrAiAccess, [ARequest.Service.Name, AStatus,
      Text]);
  Text := Format(stdErrAiStatus, [ARequest.Service.Name, AStatus, Text]);
  // no credit left: waiting does not help
  if ((AStatus = 429) or (AStatus >= 500)) and (AStatus <> 501) and
    not SameText(ErrorType, 'insufficient_quota') then
  begin
    Busy := EAiBusy.Create(Text);
    Busy.Wait := Max(0, StrToIntDef(ARetryAfter, 0));
    raise Busy;
  end;
  raise EAiError.Create(Text);
end;

procedure CheckClaudeStop(const AReason, AExplanation: string);
begin
  if AReason = 'end_turn' then
    Exit;
  if AReason = 'max_tokens' then
    raise EAiError.Create(stdErrAiLength);
  if AReason = 'model_context_window_exceeded' then
    raise EAiError.Create(stdErrAiInput);
  if AReason = 'refusal' then
    raise EAiError.CreateFmt(stdErrAiRefused, [IfThen(AExplanation <> '',
      AExplanation, stdErrAiNoReason)]);
  if AReason = 'schema_enforcement_failed' then
    raise EAiError.Create(stdErrAiSchema);
  raise EAiError.CreateFmt(stdErrAiStopped, [CleanText(AReason)]);
end;

// Attempts of other models are billed too
procedure AddIterations(AUsage: TJSONValue; var AAnswer: TAiAnswer);
var
  List, Item: TJSONValue;
  Input, Output, SumInput, SumOutput: Int64;
begin
  if AUsage = nil then
    Exit;
  GetNumber(AUsage, 'input_tokens', AAnswer.InputTokens);
  GetNumber(AUsage, 'output_tokens', AAnswer.OutputTokens);
  List := AUsage.FindValue('iterations');
  if not(List is TJSONArray) or (TJSONArray(List).Count = 0) then
    Exit;
  SumInput := 0;
  SumOutput := 0;
  for Item in TJSONArray(List) do
  begin
    Input := 0;
    Output := 0;
    GetNumber(Item, 'input_tokens', Input);
    GetNumber(Item, 'output_tokens', Output);
    Inc(SumInput, Input);
    Inc(SumOutput, Output);
  end;
  AAnswer.InputTokens := SumInput;
  AAnswer.OutputTokens := SumOutput;
end;

// The answer is a stream of events, "data: {...}"
function ReadClaude(const ARequest: TAiRequest; const AText: string)
  : TAiAnswer;
var
  Line, Kind, Reason, Explanation, S, ErrorType: string;
  Text: TStringBuilder;
  Event: TJSONObject;
  IsComplete, HasEvent: Boolean;
begin
  Result := Default (TAiAnswer);
  Result.Model := ARequest.Model;
  Reason := '';
  Explanation := '';
  IsComplete := False;
  HasEvent := False;
  Text := TStringBuilder.Create;
  try
    for Line in AText.Split([#10]) do
    begin
      if not Line.StartsWith('data:') then
        Continue;
      Event := ParseObject(Trim(Copy(Line, 6)));
      if Event = nil then
        Continue; // the last line can be cut off
      try
        Kind := GetText(Event, 'type');
        HasEvent := HasEvent or (Kind <> '');
        if Kind = 'message_start' then
        begin
          S := GetText(Event, 'message.model');
          if S <> '' then
            Result.Model := S;
          AddIterations(Event.FindValue('message.usage'), Result);
        end
        else if Kind = 'content_block_start' then
        begin
          if GetText(Event, 'content_block.type') = 'text' then
            Text.Append(GetText(Event, 'content_block.text'))
          else if GetText(Event, 'content_block.type') = 'fallback' then
          begin
            S := GetText(Event, 'content_block.to.model');
            if S <> '' then
              Result.Model := S;
          end;
        end
        else if Kind = 'content_block_delta' then
        begin
          if GetText(Event, 'delta.type') = 'text_delta' then
            Text.Append(GetText(Event, 'delta.text'));
        end
        else if Kind = 'message_delta' then
        begin
          S := GetText(Event, 'delta.stop_reason');
          if S <> '' then
            Reason := S;
          S := GetText(Event, 'delta.stop_details.explanation');
          if S <> '' then
            Explanation := CleanText(S);
          AddIterations(Event.FindValue('usage'), Result);
        end
        else if Kind = 'message_stop' then
          IsComplete := True
        else if Kind = 'error' then
        begin
          S := Format(stdErrAiStream, [ARequest.Service.Name,
            ErrorText(Event.ToJSON, ErrorType)]);
          if MatchText(ErrorType, ['overloaded_error', 'rate_limit_error',
            'api_error', 'timeout_error']) then
            raise EAiBusy.Create(S);
          raise EAiError.Create(S);
        end;
      finally
        Event.Free;
      end;
    end;
    Result.Text := Text.ToString;
  finally
    Text.Free;
  end;
  if not HasEvent then
    raise EAiError.CreateFmt(stdErrAiFormat, [ARequest.Service.Name]);
  if not IsComplete then
    raise EAiError.CreateFmt(stdErrAiIncomplete, [ARequest.Service.Name]);
  CheckClaudeStop(Reason, Explanation);
end;

function ReadOpenAI(const ARequest: TAiRequest; const AText: string)
  : TAiAnswer;
var
  Json: TJSONObject;
  Choice: TJSONValue;
  Reason, S: string;
begin
  Result := Default (TAiAnswer);
  Json := ParseObject(AText);
  try
    Choice := nil;
    if Json <> nil then
      Choice := Json.FindValue('choices[0]');
    if Choice = nil then
      raise EAiError.CreateFmt(stdErrAiFormat, [ARequest.Service.Name]);
    Result.Model := GetText(Json, 'model');
    if Result.Model = '' then
      Result.Model := ARequest.Model;
    GetNumber(Json, 'usage.prompt_tokens', Result.InputTokens);
    GetNumber(Json, 'usage.completion_tokens', Result.OutputTokens);

    S := GetText(Choice, 'message.refusal');
    if S <> '' then
      raise EAiError.CreateFmt(stdErrAiRefused, [CleanText(S)]);
    Reason := GetText(Choice, 'finish_reason');
    if Reason = 'length' then
      raise EAiError.Create(stdErrAiLength);
    if Reason = 'content_filter' then
      raise EAiError.CreateFmt(stdErrAiRefused, [Reason]);
    if Reason = '' then
      raise EAiError.CreateFmt(stdErrAiIncomplete, [ARequest.Service.Name]);
    if Reason <> 'stop' then
      raise EAiError.CreateFmt(stdErrAiStopped, [CleanText(Reason)]);
    Result.Text := GetText(Choice, 'message.content');
  finally
    Json.Free;
  end;
end;

{ Attempts }

// Rest of the time in milliseconds
function GetRest(AEnd: UInt64): Integer;
begin
  Result := Max(0, Integer(Int64(AEnd) - Int64(GetTickCount64)));
end;

function IsCanceled(const ARequest: TAiRequest): Boolean;
begin
  if Assigned(ARequest.Canceled) then
    Result := ARequest.Canceled()
  else
    Result := IsProcessCanceled;
end;

procedure CheckCanceled(const ARequest: TAiRequest);
begin
  if IsCanceled(ARequest) then
    raise EAiCanceled.Create('');
end;

function AskOnce(const ARequest: TAiRequest; const ABody: string;
  AEnd: UInt64): TAiAnswer;
var
  Thread: TRequestThread;
  IsRunning: Boolean;
  Handle: THandle;
begin
  Thread := TRequestThread.Create(GetAddress(ARequest.Service), ABody,
    GetHeaders(ARequest), Max(1, GetRest(AEnd)));
  try
    Handle := Thread.Handle;
    Thread.Start;
    repeat
      IsRunning := WaitForSingleObject(Handle, 0) = WAIT_TIMEOUT;
      Application.ProcessMessages;
      if IsRunning and (IsCanceled(ARequest) or (GetRest(AEnd) = 0)) then
      begin
        Thread.Cancel;
        Thread.WaitFor;
        CheckCanceled(ARequest);
        raise EAiError.CreateFmt(stdErrAiTimeout, [ARequest.Service.Name,
          ARequest.Timeout]);
      end;
      if IsRunning then
        MsgWaitForMultipleObjects(1, Handle, False, 50, QS_ALLINPUT);
    until not IsRunning;

    CheckCanceled(ARequest);
    if Thread.Error <> '' then
    begin
      if GetRest(AEnd) = 0 then
        raise EAiError.CreateFmt(stdErrAiTimeout, [ARequest.Service.Name,
          ARequest.Timeout]);
      raise EAiError.CreateFmt(stdErrAiConnection, [ARequest.Service.Name,
        CleanText(Thread.Error)]);
    end;
    if Thread.Status <> 200 then
      RaiseStatus(ARequest, Thread.Status, Thread.GetText, Thread.RetryAfter);
    if ARequest.Service.Kind = akClaude then
      Result := ReadClaude(ARequest, Thread.GetText)
    else
      Result := ReadOpenAI(ARequest, Thread.GetText);
  finally
    Thread.Free;
  end;
  if Trim(Result.Text) = '' then
    raise EAiError.Create(stdErrAiEmpty);
end;

procedure Wait(const ARequest: TAiRequest; ASeconds: Integer);
var
  Last: UInt64;
  Handle: THandle;
begin
  Handle := 0;
  Last := GetTickCount64 + UInt64(ASeconds) * 1000;
  while GetRest(Last) > 0 do
  begin
    Application.ProcessMessages;
    CheckCanceled(ARequest);
    MsgWaitForMultipleObjects(0, Handle, False, Min(50, GetRest(Last)),
      QS_ALLINPUT);
  end;
end;

function AskAi(const ARequest: TAiRequest; const ABefore: TProc;
  const ALog: TProc<string>): TAiAnswer;
var
  Body: string;
  Last: UInt64;
  Attempt, Seconds: Integer;
begin
  Body := CreateBody(ARequest);
  Last := GetTickCount64 + UInt64(ARequest.Timeout) * 1000;
  Attempt := 1;
  while True do
  begin
    if Assigned(ABefore) then
      ABefore();
    try
      Exit(AskOnce(ARequest, Body, Last));
    except
      on E: EAiBusy do
      begin
        Seconds := E.Wait;
        if Seconds = 0 then
          Seconds := 1 shl Attempt; // 2, 4, 8, 16
        if (Attempt = MaxAttempts) or (Seconds >= GetRest(Last) div 1000) then
          raise;
        ALog(Format(stdAiRetry, [E.Message, Seconds]));
      end;
    end;
    Wait(ARequest, Seconds);
    Inc(Attempt);
  end;
end;

end.
