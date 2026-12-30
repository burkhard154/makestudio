(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Base class for commands of plugins which start another program, for example
Help & Manual. A command describes its parameters and starts the program in
Run, the rest is the same for all.
-----------------------------------------------------------------------------*)

unit msPluginTool;

interface

uses
  System.SysUtils, System.Classes, Winapi.Windows, Winapi.ActiveX,
  Vcl.StdCtrls, makestudio_TLB;

type
  EToolError = class(Exception);

  TToolParam = record
    Name, Value: string;
  end;

  TToolCommand = class(TComponent, ICommand2, IExecCallback)
  private
    FCaption: string;
    FParams: TArray<TToolParam>;
    FOutput: string;
    function IndexOf(const AName: string): Integer;
  protected
    // Parameters are saved in this order
    procedure AddParam(const AName: string; const ADefault: string = '');
    function GetValue(const AName: string): string; virtual;
    procedure SetValue(const AName, AValue: string); virtual;
    function GetNames: TArray<string>; virtual;
    // Value with replaced variables and without quotes
    function GetText(const AName: string): string;

    // The same for a path. A relative one starts at the current folder, it must
    // be resolved before Start changes it
    function GetPath(const AName: string): string;

    // Raises EToolError if something fails
    procedure Run; virtual; abstract;
    function Edit: Boolean; virtual; abstract;
    function GetPreview: string; virtual;
    procedure AddFile(const AFilename: string); virtual; abstract;

    // Starts a program, its output is written into the log. Returns the exit
    // code
    function Start(const AProgram, AArguments, AFolder: string): Integer;
    // What the last program has written
    property Output: string read FOutput;

    // ICommand2
    function MeasureItem(Handle: Integer; BriefView: WordBool): Integer;
      safecall;
    function EditItem: WordBool; safecall;
    function ExecuteItem: WordBool; safecall;
    function DrawItem(Handle: Integer; Left: Integer; Top: Integer;
      Right: Integer; Bottom: Integer; Selected: WordBool; BriefView: WordBool;
      BkColor: OLE_COLOR): WordBool; safecall;
    procedure SetFilename(const Filename: WideString); safecall;
    function Get_Caption: WideString; safecall;
    procedure Set_Caption(const Value: WideString); safecall;
    function Get_ParamValues(const ParamName: WideString): WideString; safecall;
    procedure Set_ParamValues(const ParamName: WideString;
      const Value: WideString); safecall;
    function Get_ParamNames(Index: Integer): WideString; safecall;
    function Get_ParamCount: Integer; safecall;
    function Get_OwnerDraw: WordBool; safecall;
    function Get_PreviewText: WideString; safecall;
    function Notify(const Notification: WideString; Parameter: OleVariant)
      : OleVariant; safecall;
    function Get_Properties: IDispatch; safecall;
    // IExecCallback
    procedure CaptureOutput(const Line: WideString; var Aborted: WordBool);
      safecall;
  public
    // ACaption is saved in the file and must be English
    constructor CreateTool(const ACaption: string);
    function SafeCallException(ExceptObject: TObject; ExceptAddr: Pointer)
      : HResult; override;
    property Values[const AName: string]: string read GetValue write SetValue;
  end;

  TToolCommandClass = class of TToolCommand;

var
  // are set by the plugin
  ToolStudio: IJApplication;
  ToolCanceled: Boolean = False;

// Quotes for the command line. The text itself must not contain any
function Quote(const AText: string): string;

// A program in one of the folders for programs. "*" is possible in the name of one
// folder, then the highest number counts, for example
// 'EC Software\HelpAndManual*\helpman.exe'
function FindProgram(const APath: string): string;

// The program which opens this kind of files, for example '.lpu'
function GetAssociatedProgram(const AExtension: string): string;

// The program which the user has selected on this computer, empty if there is
// none or if it does not exist any more
function LoadProgramPath(const APlugin, AName: string): string;
procedure SaveProgramPath(const APlugin, AName, AProgram: string);

// Dialogs for the button beside an edit field. AFilter as in TOpenDialog
procedure BrowseFile(AEdit: TCustomEdit; const AFilter: string;
  ASave: Boolean = False);
procedure BrowseFolder(AEdit: TCustomEdit);

// True if the file exists and was written since then
function IsNewFile(const AFilename: string; ASince: TDateTime): Boolean;

implementation

uses
  System.Win.Registry, System.StrUtils, Vcl.Forms, Vcl.Dialogs,
  msPluginErrors, msPluginMessages;

resourcestring
  stdToolStarting = 'Starting %s';
  stdToolNotStarted = 'The program cannot be started: %s';

function Quote(const AText: string): string;
begin
  Result := AText.Replace('"', '');
  // the last backslash would protect the quote
  if Result.EndsWith('\') then
    Result := Result + '\';
  Result := '"' + Result + '"';
end;

// The number at the end, "HelpAndManual10" is newer than "HelpAndManual9"
function GetNumber(const AName: string): Double;
var
  I: Integer;
begin
  I := Length(AName);
  while (I > 0) and CharInSet(AName[I], ['0' .. '9', '.']) do
    Dec(I);
  Result := StrToFloatDef(Copy(AName, I + 1).Trim(['.']), 0,
    TFormatSettings.Invariant);
end;

function FindProgram(const APath: string): string;
var
  Root, Folder, Rest, Filename: string;
  Star, Start: Integer;
  SR: TSearchRec;
  Best: Double;
begin
  Result := '';
  Best := -1;
  for Root in [GetEnvironmentVariable('ProgramW6432'),
    GetEnvironmentVariable('ProgramFiles(x86)')] do
  begin
    if Root = '' then
      Continue;
    Filename := IncludeTrailingPathDelimiter(Root) + APath;
    Star := Pos('*', Filename);
    if Star = 0 then
    begin
      if FileExists(Filename) then
        Exit(Filename);
      Continue;
    end;
    Start := Filename.LastIndexOf('\', Star - 1) + 1;
    Folder := Copy(Filename, 1, Start);
    Rest := Copy(Filename, Pos('\', Filename, Star));
    if FindFirst(Copy(Filename, 1, Pos('\', Filename, Star) - 1), faDirectory,
      SR) = 0 then
      try
        repeat
          if (SR.Attr and faDirectory <> 0) and (GetNumber(SR.Name) > Best) and
            FileExists(Folder + SR.Name + Rest) then
          begin
            Best := GetNumber(SR.Name);
            Result := Folder + SR.Name + Rest;
          end;
        until FindNext(SR) <> 0;
      finally
        System.SysUtils.FindClose(SR);
      end;
  end;
end;

function GetAssociatedProgram(const AExtension: string): string;
var
  Registry: TRegistry;
  Name: string;

  function ReadKey(const AKey: string): string;
  begin
    Result := '';
    if Registry.OpenKeyReadOnly(AKey) then
      try
        Result := Registry.ReadString('');
      finally
        Registry.CloseKey;
      end;
  end;

begin
  Registry := TRegistry.Create(KEY_READ);
  try
    Registry.RootKey := HKEY_CLASSES_ROOT;
    Name := ReadKey(AExtension);
    if Name = '' then
      Exit('');
    Result := Trim(ReadKey(Name + '\shell\open\command'));
  finally
    Registry.Free;
  end;
  if Result.StartsWith('"') then
    Result := Copy(Result, 2, Pos('"', Result, 2) - 2)
  else if ContainsText(Result, '.exe') then
    Result := Copy(Result, 1, Pos('.exe', LowerCase(Result)) + 3);
  if not FileExists(Result) then
    Result := '';
end;

function OpenPluginKey(const APlugin: string; ARegistry: TRegistry;
  AWrite: Boolean): Boolean;
begin
  ARegistry.RootKey := HKEY_CURRENT_USER;
  Result := ARegistry.OpenKey(ToolStudio.ApplicationRegKey + '\plugins\' +
    APlugin, AWrite);
end;

function LoadProgramPath(const APlugin, AName: string): string;
var
  Registry: TRegistry;
begin
  Result := '';
  Registry := TRegistry.Create(KEY_READ);
  try
    if OpenPluginKey(APlugin, Registry, False) and Registry.ValueExists(AName)
    then
      Result := Registry.ReadString(AName);
  finally
    Registry.Free;
  end;
  if not FileExists(Result) then
    Result := '';
end;

procedure SaveProgramPath(const APlugin, AName, AProgram: string);
var
  Registry: TRegistry;
begin
  Registry := TRegistry.Create;
  try
    if OpenPluginKey(APlugin, Registry, True) then
      Registry.WriteString(AName, AProgram);
  finally
    Registry.Free;
  end;
end;

procedure BrowseFile(AEdit: TCustomEdit; const AFilter: string;
  ASave: Boolean);
var
  Dialog: TOpenDialog;
begin
  if ASave then
    Dialog := TSaveDialog.Create(nil)
  else
    Dialog := TOpenDialog.Create(nil);
  try
    Dialog.Filter := AFilter;
    if ASave then
      Dialog.Options := Dialog.Options + [ofPathMustExist]
    else
      Dialog.Options := Dialog.Options + [ofFileMustExist];
    // a path with a variable cannot be opened
    if DirectoryExists(ExtractFilePath(AEdit.Text)) then
    begin
      Dialog.InitialDir := ExtractFilePath(AEdit.Text);
      Dialog.FileName := ExtractFileName(AEdit.Text);
    end;
    if Dialog.Execute(GetParentForm(AEdit).Handle) then
      AEdit.Text := Dialog.FileName;
  finally
    Dialog.Free;
  end;
end;

procedure BrowseFolder(AEdit: TCustomEdit);
var
  Dialog: TFileOpenDialog;
begin
  Dialog := TFileOpenDialog.Create(nil);
  try
    Dialog.Options := [fdoPickFolders, fdoForceFileSystem];
    if DirectoryExists(AEdit.Text) then
      Dialog.DefaultFolder := AEdit.Text;
    if Dialog.Execute(GetParentForm(AEdit).Handle) then
      AEdit.Text := Dialog.FileName;
  finally
    Dialog.Free;
  end;
end;

function IsNewFile(const AFilename: string; ASince: TDateTime): Boolean;
const
  // resolution of the time on some drives
  TwoSeconds = 2 / SecsPerDay;
var
  Time: TDateTime;
begin
  Result := FileAge(AFilename, Time) and (Time >= ASince - TwoSeconds);
end;

{ TToolCommand }

constructor TToolCommand.CreateTool(const ACaption: string);
begin
  Create(nil);
  FCaption := ACaption;
end;

function TToolCommand.IndexOf(const AName: string): Integer;
begin
  for Result := 0 to High(FParams) do
    if SameText(FParams[Result].Name, AName) then
      Exit;
  Result := -1;
end;

procedure TToolCommand.AddParam(const AName, ADefault: string);
var
  P: TToolParam;
begin
  P.Name := AName;
  P.Value := ADefault;
  FParams := FParams + [P];
end;

function TToolCommand.GetNames: TArray<string>;
var
  P: TToolParam;
begin
  Result := nil;
  for P in FParams do
    Result := Result + [P.Name];
end;

function TToolCommand.GetValue(const AName: string): string;
var
  I: Integer;
begin
  Result := '';
  I := IndexOf(AName);
  if I >= 0 then
    Result := FParams[I].Value;
end;

procedure TToolCommand.SetValue(const AName, AValue: string);
var
  I: Integer;
begin
  I := IndexOf(AName);
  if I >= 0 then
    FParams[I].Value := AValue;
end;

function TToolCommand.GetText(const AName: string): string;
begin
  Result := ToolStudio.Variables.ReplaceVarsInString(Values[AName]);
  Result := Trim(Result.Replace('"', ''));
end;

function TToolCommand.GetPath(const AName: string): string;
begin
  Result := GetText(AName);
  if Result <> '' then
    Result := ExpandFileName(Result);
end;

function TToolCommand.GetPreview: string;
var
  P: TToolParam;
begin
  Result := '';
  for P in FParams do
    if P.Value <> '' then
      Result := Result + IfThen(Result <> '', sLineBreak) + P.Name + ': ' +
        P.Value;
end;

function TToolCommand.Start(const AProgram, AArguments,
  AFolder: string): Integer;
var
  Callback: IExecCallback;
begin
  FOutput := '';
  if not FileExists(AProgram) then
    raise EToolError.CreateFmt(stdToolNotStarted, [AProgram]);
  ToolStudio.LogMessage(Format(stdToolStarting, [Quote(AProgram) + ' ' +
    AArguments]));
  GetInterface(IExecCallback, Callback);
  Result := ToolStudio.ExecCmdLine(Quote(AProgram), AArguments, AFolder, Callback);
end;

procedure TToolCommand.CaptureOutput(const Line: WideString;
  var Aborted: WordBool);
begin
  Aborted := ToolCanceled;
  FOutput := FOutput + Line + sLineBreak;
  ToolStudio.LogMessage(Line);
  AddToolMessage(ToolStudio, Line);
end;

function TToolCommand.ExecuteItem: WordBool;
begin
  Result := False;
  ToolCanceled := False;
  try
    Run;
    Result := not ToolCanceled;
  except
    on E: EToolError do
    begin
      if ToolCanceled then
        Exit;
      ToolStudio.LogMessage(E.Message);
      SetPluginError(ToolStudio, 0, E.Message);
    end;
  end;
end;

function TToolCommand.EditItem: WordBool;
begin
  Result := Edit;
end;

function TToolCommand.SafeCallException(ExceptObject: TObject;
  ExceptAddr: Pointer): HResult;
begin
  Result := PluginSafeCallException(ExceptObject, ExceptAddr);
end;

procedure TToolCommand.SetFilename(const Filename: WideString);
begin
  AddFile(Filename);
end;

function TToolCommand.Get_Caption: WideString;
begin
  Result := FCaption;
end;

procedure TToolCommand.Set_Caption(const Value: WideString);
begin
  FCaption := Value;
end;

function TToolCommand.Get_ParamValues(const ParamName: WideString): WideString;
begin
  Result := GetValue(ParamName);
end;

procedure TToolCommand.Set_ParamValues(const ParamName, Value: WideString);
begin
  SetValue(ParamName, Value);
end;

function TToolCommand.Get_ParamNames(Index: Integer): WideString;
begin
  Result := GetNames[Index];
end;

function TToolCommand.Get_ParamCount: Integer;
begin
  Result := Length(GetNames);
end;

function TToolCommand.Get_OwnerDraw: WordBool;
begin
  Result := False;
end;

function TToolCommand.Get_PreviewText: WideString;
begin
  Result := GetPreview;
end;

function TToolCommand.MeasureItem(Handle: Integer; BriefView: WordBool)
  : Integer;
begin
  Result := -1; // automatic
end;

function TToolCommand.DrawItem(Handle, Left, Top, Right, Bottom: Integer;
  Selected, BriefView: WordBool; BkColor: OLE_COLOR): WordBool;
begin
  Result := True; // automatic
end;

function TToolCommand.Notify(const Notification: WideString;
  Parameter: OleVariant): OleVariant;
begin
  Result := 0;
end;

function TToolCommand.Get_Properties: IDispatch;
begin
  Result := nil;
end;

end.
