(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Command which updates the string lists of a Passolo project and creates the
translated files.
-----------------------------------------------------------------------------*)

unit passolo_Module;

interface

uses
  System.SysUtils, System.Classes, Winapi.Windows, makestudio_TLB,
  msPluginTool;

type
  TPassoloCommand = class(TToolCommand)
  protected
    procedure Run; override;
    function Edit: Boolean; override;
    function GetPreview: string; override;
    procedure AddFile(const AFilename: string); override;
  public
    constructor Create(AOwner: TComponent); override;
  end;

  TPassoloCommandCallback = class(TComponent, ICommandCallback)
    function CreateCommand: IDispatch; safecall;
    procedure SetCanceled(aCanceled: WordBool); safecall;
    function GetIdentifier: WideString; safecall;
  end;

var
  PassoloCommandCallback: TPassoloCommandCallback;

const
  IDPassoloCommand = 'passolo.translate';

// The selected or the installed program
function GetPassoloProgram: string;

implementation

uses
  System.Win.Registry, msLanguage, passolo_Vars, passolo_EditPassoloModule;

const
  // Update of the string lists and creation of the files, in every version
  DefaultCommands = '/batch';

// Passolo 5 has only registered its type library
function GetPassolo5: string;
var
  Registry: TRegistry;
begin
  Result := '';
  Registry := TRegistry.Create(KEY_READ);
  try
    Registry.RootKey := HKEY_CLASSES_ROOT;
    if Registry.OpenKeyReadOnly
      ('TypeLib\{6EAFC284-E3E9-4D1D-90C7-62B962F3033C}\1.0\0\win32') then
      Result := Registry.ReadString('');
  finally
    Registry.Free;
  end;
  if not FileExists(Result) then
    Result := '';
end;

function GetPassoloProgram: string;
var
  Path, Console: string;
begin
  Result := LoadProgramPath(stdcPluginKey, stdcProgramPath);
  if Result = '' then
    for Path in ['RWS\Passolo\Passolo*\psl.exe', 'RWS\Passolo*\psl.exe',
      'Trados\Passolo\Passolo*\psl.exe',
      'SDL\SDL Passolo\*Passolo*\psl.exe'] do
      if Result = '' then
        Result := FindProgram(Path);
  if Result = '' then
    Result := GetAssociatedProgram('.lpu');
  if Result = '' then
    Result := GetPassolo5;
  // the same for the command line, it shows what it does
  Console := ExtractFilePath(Result) + 'pslcmd.exe';
  if (Result <> '') and FileExists(Console) then
    Result := Console;
end;

function GetErrorText(AExitCode: Integer): string;
begin
  case AExitCode of
    3:
      Result := stdeTranslationList;
    4:
      Result := stdeSourceList;
    5:
      Result := stdeTargetFile;
    10:
      Result := stdeProject;
    98:
      Result := stdeNoFreeLicense;
    99:
      Result := stdeLicense;
  else
    Result := stdeUnknown;
  end;
  Result := Format(stdeExitCode, [Result, AExitCode]);
end;

{ TPassoloCommand }

constructor TPassoloCommand.Create(AOwner: TComponent);
begin
  inherited;
  AddParam(stdcProjectPath);
  AddParam(stdcCommands);
end;

function TPassoloCommand.Edit: Boolean;
begin
  Result := EditPassolo(Self);
end;

procedure TPassoloCommand.AddFile(const AFilename: string);
begin
  Values[stdcProjectPath] := AFilename;
end;

function TPassoloCommand.GetPreview: string;
begin
  Result := stdProjectPath + ' ' + Values[stdcProjectPath];
  if Values[stdcCommands] <> '' then
    Result := Result + sLineBreak + stdCommands + ' ' + Values[stdcCommands];
end;

procedure TPassoloCommand.Run;
var
  Project, Passolo, Commands: string;
  ExitCode: Integer;
begin
  ToolStudio.LogMessage(stdStartingBatch);
  Project := GetPath(stdcProjectPath);
  if not FileExists(Project) then
    raise EToolError.CreateFmt(stdeFileNotFound, [Project]);
  Passolo := GetPassoloProgram;
  if Passolo = '' then
    raise EToolError.Create(stdErrNoPassoloExec);
  Commands := Trim(ToolStudio.Variables.ReplaceVarsInString
    (Values[stdcCommands]));
  if Commands = '' then
    Commands := DefaultCommands;
  ExitCode := Start(Passolo, Quote(Project) + ' ' + Commands,
    ExtractFilePath(Project));
  if (ExitCode <> 0) and not ToolCanceled then
    raise EToolError.Create(GetErrorText(ExitCode));
end;

{ TPassoloCommandCallback }

function TPassoloCommandCallback.CreateCommand: IDispatch;
begin
  Result := ICommand2(TPassoloCommand.CreateTool(EnglishText(@stdPassoloCaption)));
end;

procedure TPassoloCommandCallback.SetCanceled(aCanceled: WordBool);
begin
  ToolCanceled := aCanceled;
end;

function TPassoloCommandCallback.GetIdentifier: WideString;
begin
  Result := IDPassoloCommand;
end;

end.
