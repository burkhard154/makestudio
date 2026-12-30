(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Error handling of the program control: commands try, except, finally and
raise, and the information about the last error.
-----------------------------------------------------------------------------*)

unit msErrorHandling;

interface

uses
  Winapi.ActiveX, System.Classes, System.SysUtils, System.Variants,
  makestudio_TLB, msVarHandler;

const
  // must start with "block." like all commands with begin and end
  IDTRYBlock = 'block.try';
  IDEXCEPTBlock = 'block.except';
  IDFINALLYBlock = 'block.finally';
  IDRAISE = 'command.raise';
  IDWARNING = 'command.warning';

  // Variables which describe the last error
  stdcErrorMessage = 'ErrorMessage';
  stdcErrorCode = 'ErrorCode';
  stdcErrorCommand = 'ErrorCommand';
  stdcErrorLine = 'ErrorLine';
  stdcErrorFile = 'ErrorFile';
  // Numbers of the whole run
  stdcErrorCount = 'ErrorCount';
  stdcWarningCount = 'WarningCount';

  stdcRaiseMessage = 'Message';
  stdcRaiseCode = 'Code';

  // used if a command fails without giving a code
  DefaultErrorCode = 1;

type
  TProgramError = record
    Code: Integer;
    Message: string;
    Command: string;
    Line: Integer; // command, starting with 1, 0 = not known
    FileLine: Integer; // line of the text if the file cannot be read
    Filename: string;
    // its messages, see msMessages: first one and the one after the last
    MessageId: Integer; // its messages have the same ErrorId
    function IsEmpty: Boolean;
    procedure Clear;
  end;

  // Commands without parameters: try, except, finally
  TErrorBlock = class(TComponent, ICommand, ICommand2)
  private
    FCaption: string;
  protected
    function MeasureItem(Handle: Integer; BriefView: WordBool)
      : Integer; safecall;
    function EditItem: WordBool; virtual; safecall;
    function ExecuteItem: WordBool; virtual; safecall;
    function DrawItem(Handle: Integer; Left: Integer; Top: Integer;
      Right: Integer; Bottom: Integer; Selected: WordBool; BriefView: WordBool;
      BkColor: OLE_COLOR): WordBool; safecall;
    procedure SetFilename(const Filename: WideString); virtual; safecall;
    function Get_Caption: WideString; virtual; safecall;
    procedure Set_Caption(const Value: WideString); safecall;
    function Get_ParamValues(const ParamName: WideString): WideString;
      virtual; safecall;
    procedure Set_ParamValues(const ParamName: WideString;
      const Value: WideString); virtual; safecall;
    function Get_ParamNames(Index: Integer): WideString; virtual; safecall;
    function Get_ParamCount: Integer; virtual; safecall;
    function Get_OwnerDraw: WordBool; safecall;
    function Get_PreviewText: WideString; virtual; safecall;
    function Notify(const Notification: WideString; Parameter: OleVariant)
      : OleVariant; virtual; safecall;
    function Get_Properties: IDispatch; safecall;
  public
    constructor CreateBlock(const ACaption: string); virtual;
    // keeps the message of an exception, like PluginSafeCallException
    function SafeCallException(ExceptObject: TObject; ExceptAddr: Pointer)
      : HResult; override;
  end;

  TErrorBlockClass = class of TErrorBlock;

  // Raises an error, or passes on the current one if there is no message
  TRaiseCommand = class(TErrorBlock)
  private
    FErrorMessage: string;
    FErrorCode: Integer;
  protected
    function EditItem: WordBool; override; safecall;
    function ExecuteItem: WordBool; override; safecall;
    function Get_Caption: WideString; override; safecall;
    function Get_ParamValues(const ParamName: WideString): WideString;
      override; safecall;
    procedure Set_ParamValues(const ParamName: WideString;
      const Value: WideString); override; safecall;
    function Get_ParamNames(Index: Integer): WideString; override; safecall;
    function Get_ParamCount: Integer; override; safecall;
  public
    constructor CreateBlock(const ACaption: string); override;

    property ErrorMessage: string read FErrorMessage write FErrorMessage;
    property ErrorCode: Integer read FErrorCode write FErrorCode;
  end;

  // Adds a warning to the messages, the program continues
  TWarningCommand = class(TErrorBlock)
  private
    FText: string;
  protected
    function EditItem: WordBool; override; safecall;
    function ExecuteItem: WordBool; override; safecall;
    function Get_Caption: WideString; override; safecall;
    function Get_ParamValues(const ParamName: WideString): WideString;
      override; safecall;
    procedure Set_ParamValues(const ParamName: WideString;
      const Value: WideString); override; safecall;
    function Get_ParamNames(Index: Integer): WideString; override; safecall;
    function Get_ParamCount: Integer; override; safecall;
  public
    property Text: string read FText write FText;
  end;

  // Creates the commands above
  TErrorBlockCallback = class(TComponent, ICommandCallback)
  private
    FBlockClass: TErrorBlockClass;
    FIdentifier: string;
    FCaption: string;
  protected
    function CreateCommand: IDispatch; safecall;
    procedure SetCanceled(ACanceled: WordBool); safecall;
    function GetIdentifier: WideString; safecall;
  public
    constructor CreateFor(ABlockClass: TErrorBlockClass;
      const AIdentifier, ACaption: string);
  end;

// Information about the running command: is reset before each command and
// filled by the command itself (IJApplication3.SetErrorInfo), by ExecCmdLine
// (exit code) or by a failed include file (complete error)
procedure ResetCommandError;
procedure SetCommandError(ACode: Integer; const AMessage: string);
procedure SetCommandExitCode(ACode: Integer);
procedure SetIncludeError(const AError: TProgramError);
function HasCommandError: Boolean;
function GetCommandError(const ACommand, AFilename: string; ALine: Integer)
  : TProgramError;

procedure AddErrorVariables(AVarhandler: TxVarHandler; const ACategory: string);
procedure SetErrorVariables(AVarhandler: TxVarHandler;
  const AError: TProgramError);

// keywords of the scripts are not translated
const
  stdTRYCaption = 'try';
  stdEXCEPTCaption = 'except';
  stdFINALLYCaption = 'finally';

resourcestring
  stdRAISECaption = 'raise error';
  stdWARNINGCaption = 'warning';
  stdRAISEAgainCaption = 'raise error again';
  stdErrCommandFailed = 'Command "%s" failed';
  stdErrCommandFailedCode = 'Command "%s" failed (exit code %d)';
  stdErrRaiseWithoutError =
    '"raise error" without a message is only allowed after "except"';

implementation

uses
  System.Win.ComObj, msSecrets, msEditRaise, msMessages, msProgram, msUtils;

var
  CommandMessage: string;
  CommandCode: Integer;
  CommandExitCode: Integer;
  IncludeError: TProgramError;

{ TProgramError }

function TProgramError.IsEmpty: Boolean;
begin
  Result := (Line = 0) and (Message = '');
end;

procedure TProgramError.Clear;
begin
  Self := Default (TProgramError);
end;

procedure ResetCommandError;
begin
  CommandMessage := '';
  CommandCode := 0;
  CommandExitCode := 0;
  IncludeError.Clear;
end;

procedure SetCommandError(ACode: Integer; const AMessage: string);
begin
  CommandCode := ACode;
  CommandMessage := MaskSecrets(Trim(AMessage));
end;

procedure SetCommandExitCode(ACode: Integer);
begin
  CommandExitCode := ACode;
end;

procedure SetIncludeError(const AError: TProgramError);
begin
  IncludeError := AError;
end;

function HasCommandError: Boolean;
begin
  Result := (CommandMessage <> '') or not IncludeError.IsEmpty;
end;

function GetCommandError(const ACommand, AFilename: string; ALine: Integer)
  : TProgramError;
begin
  // the error happened in an include file: keep the original position
  if not IncludeError.IsEmpty then
    Exit(IncludeError);

  Result.Clear;
  Result.Command := ACommand;
  Result.Filename := AFilename;
  Result.Line := ALine;

  Result.Code := CommandCode;
  if Result.Code = 0 then
    Result.Code := CommandExitCode;

  Result.Message := CommandMessage;
  if Result.Message = '' then
    if Result.Code <> 0 then
      Result.Message := Format(stdErrCommandFailedCode, [ACommand, Result.Code])
    else
      Result.Message := Format(stdErrCommandFailed, [ACommand]);

  if Result.Code = 0 then
    Result.Code := DefaultErrorCode;
end;

procedure AddErrorVariables(AVarhandler: TxVarHandler; const ACategory: string);
begin
  AVarhandler.AddVar(stdcErrorMessage, ACategory, '');
  AVarhandler.AddVar(stdcErrorCode, ACategory, 0);
  AVarhandler.AddVar(stdcErrorCommand, ACategory, '');
  AVarhandler.AddVar(stdcErrorLine, ACategory, 0);
  AVarhandler.AddVar(stdcErrorFile, ACategory, '');
  AVarhandler.AddVar(stdcErrorCount, ACategory, 0);
  AVarhandler.AddVar(stdcWarningCount, ACategory, 0);
end;

procedure SetErrorVariables(AVarhandler: TxVarHandler;
  const AError: TProgramError);
begin
  AVarhandler.SetVar(stdcErrorMessage, MaskSecrets(AError.Message));
  AVarhandler.SetVar(stdcErrorCode, AError.Code);
  AVarhandler.SetVar(stdcErrorCommand, AError.Command);
  AVarhandler.SetVar(stdcErrorLine, AError.Line);
  AVarhandler.SetVar(stdcErrorFile, AError.Filename);
end;

{ TErrorBlock }

constructor TErrorBlock.CreateBlock(const ACaption: string);
begin
  inherited Create(nil);
  FCaption := ACaption;
end;

function TErrorBlock.MeasureItem(Handle: Integer; BriefView: WordBool): Integer;
begin
  Result := -1; // auto
end;

function TErrorBlock.DrawItem(Handle, Left, Top, Right, Bottom: Integer;
  Selected, BriefView: WordBool; BkColor: OLE_COLOR): WordBool;
begin
  Result := True; // auto
end;

function TErrorBlock.SafeCallException(ExceptObject: TObject;
  ExceptAddr: Pointer): HResult;
begin
  Result := HandleSafeCallException(ExceptObject, ExceptAddr, ICommand, '', '');
end;

function TErrorBlock.EditItem: WordBool;
begin
  Result := True;
end;

function TErrorBlock.ExecuteItem: WordBool;
begin
  Result := True; // the flow is controlled by TProgram
end;

procedure TErrorBlock.SetFilename(const Filename: WideString);
begin
end;

function TErrorBlock.Get_Caption: WideString;
begin
  Result := FCaption;
end;

procedure TErrorBlock.Set_Caption(const Value: WideString);
begin
end;

function TErrorBlock.Get_ParamValues(const ParamName: WideString): WideString;
begin
  Result := '';
end;

procedure TErrorBlock.Set_ParamValues(const ParamName, Value: WideString);
begin
end;

function TErrorBlock.Get_ParamNames(Index: Integer): WideString;
begin
  Result := '';
end;

function TErrorBlock.Get_ParamCount: Integer;
begin
  Result := 0;
end;

function TErrorBlock.Get_OwnerDraw: WordBool;
begin
  Result := False;
end;

function TErrorBlock.Get_PreviewText: WideString;
begin
  Result := '';
end;

function TErrorBlock.Notify(const Notification: WideString;
  Parameter: OleVariant): OleVariant;
begin
  Result := varEmpty;
end;

function TErrorBlock.Get_Properties: IDispatch;
begin
  Result := nil;
end;

{ TRaiseCommand }

constructor TRaiseCommand.CreateBlock(const ACaption: string);
begin
  inherited CreateBlock(ACaption);
  FErrorCode := DefaultErrorCode;
end;

function TRaiseCommand.EditItem: WordBool;
begin
  Result := DlgEditRaise(Self);
end;

function TRaiseCommand.ExecuteItem: WordBool;
begin
  // TProgram replaces the variables and controls the flow
  Result := False;
end;

function TRaiseCommand.Get_Caption: WideString;
begin
  if FErrorMessage = '' then
    Result := stdRAISEAgainCaption
  else
    Result := stdRAISECaption + ' "' + FErrorMessage + '"';
end;

function TRaiseCommand.Get_ParamValues(const ParamName: WideString): WideString;
begin
  Result := '';
  if SameText(ParamName, stdcRaiseMessage) then
    Result := FErrorMessage
  else if SameText(ParamName, stdcRaiseCode) then
    Result := IntToStr(FErrorCode);
end;

procedure TRaiseCommand.Set_ParamValues(const ParamName, Value: WideString);
begin
  if SameText(ParamName, stdcRaiseMessage) then
    FErrorMessage := Value
  else if SameText(ParamName, stdcRaiseCode) then
    FErrorCode := StrToIntDef(Value, DefaultErrorCode);
end;

function TRaiseCommand.Get_ParamNames(Index: Integer): WideString;
begin
  Result := '';
  case Index of
    0:
      Result := stdcRaiseMessage;
    1:
      Result := stdcRaiseCode;
  end;
end;

function TRaiseCommand.Get_ParamCount: Integer;
begin
  Result := 2;
end;

{ TWarningCommand }

function TWarningCommand.EditItem: WordBool;
begin
  Result := DlgEditWarning(Self);
end;

function TWarningCommand.ExecuteItem: WordBool;
var
  S: string;
begin
  S := VarhandlerRef.ReplaceVarsInString(FText);
  AddLog(S);
  AddRunMessage(rmWarning, S);
  Result := True;
end;

function TWarningCommand.Get_Caption: WideString;
begin
  Result := stdWARNINGCaption + ' "' + FText + '"';
end;

function TWarningCommand.Get_ParamValues(const ParamName: WideString)
  : WideString;
begin
  Result := '';
  if SameText(ParamName, stdcRaiseMessage) then
    Result := FText;
end;

procedure TWarningCommand.Set_ParamValues(const ParamName, Value: WideString);
begin
  if SameText(ParamName, stdcRaiseMessage) then
    FText := Value;
end;

function TWarningCommand.Get_ParamNames(Index: Integer): WideString;
begin
  Result := stdcRaiseMessage;
end;

function TWarningCommand.Get_ParamCount: Integer;
begin
  Result := 1;
end;

{ TErrorBlockCallback }

constructor TErrorBlockCallback.CreateFor(ABlockClass: TErrorBlockClass;
  const AIdentifier, ACaption: string);
begin
  inherited Create(nil);
  FBlockClass := ABlockClass;
  FIdentifier := AIdentifier;
  FCaption := ACaption;
end;

function TErrorBlockCallback.CreateCommand: IDispatch;
begin
  Result := ICommand2(FBlockClass.CreateBlock(FCaption));
end;

procedure TErrorBlockCallback.SetCanceled(ACanceled: WordBool);
begin
end;

function TErrorBlockCallback.GetIdentifier: WideString;
begin
  Result := FIdentifier;
end;

end.
