(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Command which creates setups with the Wise Installation System (.wse) or
Wise for Windows Installer (.wsi), written for version 10.
-----------------------------------------------------------------------------*)

unit wise_Module;

interface

uses
  System.SysUtils, System.Classes, Winapi.Windows, makestudio_TLB,
  msPluginTool;

type
  TWiseCommand = class(TToolCommand)
  private
    FProjects: TStringList;
    function GetProjectIndex(const AName: string): Integer;
    function GetWiseProgram(const AProject: string): string;
    procedure Compile(const AProject, AFolder: string; ASetups: TStrings);
  protected
    function GetNames: TArray<string>; override;
    function GetValue(const AName: string): string; override;
    procedure SetValue(const AName, AValue: string); override;
    procedure Run; override;
    function Edit: Boolean; override;
    function GetPreview: string; override;
    procedure AddFile(const AFilename: string); override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    property Projects: TStringList read FProjects;
  end;

  TWiseCommandCallback = class(TComponent, ICommandCallback)
    function CreateCommand: IDispatch; safecall;
    procedure SetCanceled(aCanceled: WordBool); safecall;
    function GetIdentifier: WideString; safecall;
  end;

var
  WiseCommandCallback: TWiseCommandCallback;

const
  IDWiseCommand = 'wise.wiseinstaller';

// The installed program for this project, empty if there is none
function FindWise(const AProject: string): string;

implementation

uses
  System.IOUtils, msLanguage, msPluginResults, wise_Vars, wise_EditWiseModule;

function IsWindowsInstaller(const AProject: string): Boolean;
begin
  Result := SameText(ExtractFileExt(AProject), '.wsi');
end;

function GetProgramName(const AProject: string): string;
begin
  if IsWindowsInstaller(AProject) then
    Result := 'WfWI.exe'
  else
    Result := 'Wise32.exe';
end;

function FindWise(const AProject: string): string;
var
  Folder: string;
begin
  Result := '';
  for Folder in ['Wise', 'Wise Package Studio*', 'Wise Installation System*',
    'Wise for Windows Installer*', 'Wise InstallBuilder*'] do
    if Result = '' then
      Result := FindProgram(Folder + '\' + GetProgramName(AProject));
  if Result = '' then
    if IsWindowsInstaller(AProject) then
      Result := GetAssociatedProgram('.wsi')
    else
      Result := GetAssociatedProgram('.wse');
end;

{ TWiseCommand }

constructor TWiseCommand.Create(AOwner: TComponent);
begin
  inherited;
  FProjects := TStringList.Create;
  AddParam(stdcExecPath);
  AddParam(stdcOutputDir);
  AddParam(stdcOptions);
end;

destructor TWiseCommand.Destroy;
begin
  FProjects.Free;
  inherited;
end;

function TWiseCommand.GetNames: TArray<string>;
var
  I: Integer;
begin
  // the count must be in front of the projects
  Result := inherited GetNames + [stdcProjectCount];
  for I := 1 to FProjects.Count do
    Result := Result + [Format(stdcProjects, [I])];
end;

function TWiseCommand.GetProjectIndex(const AName: string): Integer;
begin
  for Result := 0 to FProjects.Count - 1 do
    if SameText(Format(stdcProjects, [Result + 1]), AName) then
      Exit;
  Result := -1;
end;

function TWiseCommand.GetValue(const AName: string): string;
begin
  if SameText(AName, stdcProjectCount) then
    Result := IntToStr(FProjects.Count)
  else if GetProjectIndex(AName) >= 0 then
    Result := FProjects[GetProjectIndex(AName)]
  else
    Result := inherited GetValue(AName);
end;

procedure TWiseCommand.SetValue(const AName, AValue: string);
var
  I: Integer;
begin
  if SameText(AName, stdcProjectCount) then
  begin
    FProjects.Clear;
    for I := 1 to StrToIntDef(AValue, 0) do
      FProjects.Add('');
  end
  else if GetProjectIndex(AName) >= 0 then
    FProjects[GetProjectIndex(AName)] := AValue
  else
    inherited SetValue(AName, AValue);
end;

function TWiseCommand.Edit: Boolean;
begin
  Result := EditWise(Self);
end;

procedure TWiseCommand.AddFile(const AFilename: string);
begin
  FProjects.Add(AFilename);
end;

function TWiseCommand.GetPreview: string;
var
  S: string;
begin
  Result := stdProjects;
  for S in FProjects do
    Result := Result + sLineBreak + '  ' + S;
  if Values[stdcOutputDir] <> '' then
    Result := Result + sLineBreak + stdOutputDir + ' ' + Values[stdcOutputDir];
end;

function TWiseCommand.GetWiseProgram(const AProject: string): string;
var
  Selected: string;
begin
  Selected := GetPath(stdcExecPath);
  // both programs are in the same folder
  if Selected <> '' then
    if IsWindowsInstaller(AProject) then
      Selected := ExtractFilePath(Selected) + GetProgramName(AProject);
  if (Selected <> '') and FileExists(Selected) then
    Exit(Selected);
  Result := FindWise(AProject);
  if Result = '' then
    raise EToolError.Create(stdErrNoWiseExec);
  if Selected <> '' then
    ToolStudio.LogMessage(Format(stdOtherProgram, [Selected, Result]));
end;

procedure TWiseCommand.Compile(const AProject, AFolder: string;
  ASetups: TStrings);
var
  Setup, Target, Arguments, OldFolder: string;
  ExitCode: Integer;
  Started: TDateTime;
begin
  if not FileExists(AProject) then
    raise EToolError.CreateFmt(stdeFileNotFound, [AProject]);
  Target := '';
  if IsWindowsInstaller(AProject) then
  begin
    Setup := ChangeFileExt(AProject, '.msi');
    Arguments := Quote(AProject) + ' /c';
    if AFolder <> '' then
    begin
      Setup := AFolder + ExtractFileName(Setup);
      Arguments := Arguments + ' /o ' + Quote(Setup);
    end;
    if Values[stdcOptions] <> '' then
      Arguments := Arguments + ' ' + ToolStudio.Variables.ReplaceVarsInString
        (Values[stdcOptions]);
  end
  else
  begin
    // the setup is created beside the project
    Setup := ChangeFileExt(AProject, '.exe');
    if AFolder <> '' then
      Target := AFolder + ExtractFileName(Setup);
    Arguments := '/c /s';
    if Values[stdcOptions] <> '' then
      Arguments := Arguments + ' ' + ToolStudio.Variables.ReplaceVarsInString
        (Values[stdcOptions]);
    Arguments := Arguments + ' ' + Quote(AProject);
  end;

  Started := Now;
  // the following commands must not notice the other folder
  OldFolder := GetCurrentDir;
  try
    ExitCode := Start(GetWiseProgram(AProject), Arguments,
      ExtractFilePath(AProject));
  finally
    SetCurrentDir(OldFolder);
  end;
  if ToolCanceled then
    Exit;
  if ExitCode <> 0 then
    raise EToolError.CreateFmt(stdeExitCode, [ExitCode, AProject]);

  if not IsNewFile(Setup, Started) then
  begin
    if AFolder <> '' then
      raise EToolError.CreateFmt(stdeNoSetup, [Setup]);
    // the project can use another name
    ToolStudio.LogMessage(Format(stdeNoSetup, [Setup]));
    Exit;
  end;
  if (Target <> '') and not SameText(Target, Setup) then
  begin
    try
      TFile.Copy(Setup, Target, True);
      TFile.Delete(Setup);
    except
      on E: Exception do
        raise EToolError.Create(E.Message);
    end;
    ToolStudio.LogMessage(Format(stdMoved, [Setup, Target]));
    Setup := Target;
  end;
  ASetups.Add(Setup);
end;

procedure TWiseCommand.Run;
var
  Setups, Files: TStringList;
  Folder, Project: string;
begin
  ToolStudio.LogMessage(stdStartingBatch);
  if FProjects.Count = 0 then
    raise EToolError.Create(stdErrNoProjects);
  Folder := GetText(stdcOutputDir);
  if Folder <> '' then
  begin
    Folder := IncludeTrailingPathDelimiter(ExpandFileName(Folder));
    if not ForceDirectories(Folder) then
      raise EToolError.CreateFmt(stdeFolder, [Folder]);
  end;
  Setups := TStringList.Create;
  Files := TStringList.Create;
  try
    // all of them first, the current folder changes with every start
    for Project in FProjects do
      Files.Add(ExpandFileName(Trim(string(ToolStudio.Variables.
        ReplaceVarsInString(Project)).Replace('"', ''))));
    for Project in Files do
    begin
      Compile(Project, Folder, Setups);
      if ToolCanceled then
        Exit;
    end;
    if Setups.Count > 0 then
      SetPluginResult(ToolStudio, Setups.Text.TrimRight);
  finally
    Files.Free;
    Setups.Free;
  end;
end;

{ TWiseCommandCallback }

function TWiseCommandCallback.CreateCommand: IDispatch;
begin
  Result := ICommand2(TWiseCommand.CreateTool(EnglishText(@stdWiseCaption)));
end;

procedure TWiseCommandCallback.SetCanceled(aCanceled: WordBool);
begin
  ToolCanceled := aCanceled;
end;

function TWiseCommandCallback.GetIdentifier: WideString;
begin
  Result := IDWiseCommand;
end;

end.
