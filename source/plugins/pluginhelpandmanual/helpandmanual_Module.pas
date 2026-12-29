(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Command which creates the help files of a Help+Manual project.
Tested with version 8, written for the command line of version 10.
-----------------------------------------------------------------------------*)

unit helpandmanual_Module;

interface

uses
  System.SysUtils, System.Classes, Winapi.Windows, makestudio_TLB,
  msPluginTool;

type
  // The numbers are saved in the files
  THelpFormat = (hfHlp, hfChm, hfHtml, hfPdf, hfRtf, hfExe, hfDocx, hfEpub,
    hfMarkdown);

  THelpandmanualCommand = class(TToolCommand)
  private
    function GetFormat: THelpFormat;
    function GetOutput(const AProject: string): string;
  protected
    procedure Run; override;
    function Edit: Boolean; override;
    function GetPreview: string; override;
    procedure AddFile(const AFilename: string); override;
  public
    constructor Create(AOwner: TComponent); override;
  end;

  THelpandmanualCommandCallback = class(TComponent, ICommandCallback)
    function CreateCommand: IDispatch; safecall;
    procedure SetCanceled(aCanceled: WordBool); safecall;
    function GetIdentifier: WideString; safecall;
  end;

var
  HelpandmanualCommandCallback: THelpandmanualCommandCallback;

const
  IDHelpandmanualCommand = 'helpman.compile';

  // Extension of the created file
  HelpExtensions: array [THelpFormat] of string = ('.hlp', '.chm', '.html',
    '.pdf', '.rtf', '.exe', '.docx', '.epub', '.md');
  HelpFormatNames: array [THelpFormat] of string = ('WinHelp (hlp)',
    'HTML Help (chm)', 'HTML', 'PDF', 'RTF', 'eBook (exe)', 'Word (docx)',
    'ePUB', 'Markdown');

// The program for this project, the selected or the newest installed one
function GetHelpProgram(const AProject: string): string;

implementation

uses
  System.Win.Registry, System.StrUtils, System.IOUtils, msLanguage, msPluginResults,
  helpandmanual_Vars, helpandmanual_EditHelpandmanualModule;

const
  Switches: array [THelpFormat] of string = ('/HLP', '/CHM', '/HTML', '/PDF',
    '/RTF', '/EXE', '/DOCX', '/EPUB', '/MKD');
  // Exit codes of Help+Manual
  ExitWarnings = 2;

// Projects of the versions 3 and 4 have their own program
function IsVersion3Or4(const AProject: string): Boolean;
begin
  Result := MatchText(ExtractFileExt(AProject), ['.hm3', '.hm4']);
end;

function ReadAppPath(const AKey: string): string;
var
  Registry: TRegistry;
begin
  Result := '';
  Registry := TRegistry.Create(KEY_READ);
  try
    Registry.RootKey := HKEY_CURRENT_USER;
    if Registry.OpenKeyReadOnly(AKey) and Registry.ValueExists('AppPath') then
      Result := Registry.ReadString('AppPath');
  finally
    Registry.Free;
  end;
end;

function GetHelpProgram(const AProject: string): string;
begin
  if SameText(ExtractFileExt(AProject), '.hm3') then
    Exit(ReadAppPath('Software\EC\Help&Manual3'));
  if SameText(ExtractFileExt(AProject), '.hm4') then
    Exit(ReadAppPath('Software\ECSOFTWARE\Help & Manual 4'));
  Result := LoadProgramPath(stdcPluginKey, stdcCompilerPath);
  if Result = '' then
    Result := FindProgram('EC Software\HelpAndManual*\HELPMAN.EXE');
  if Result = '' then
    Result := GetAssociatedProgram('.hmxz');
end;

{ THelpandmanualCommand }

constructor THelpandmanualCommand.Create(AOwner: TComponent);
begin
  inherited;
  AddParam(stdcProjectPath);
  AddParam(stdcOutputFile);
  AddParam(stdcOutputOpt, IntToStr(Ord(hfChm)));
  AddParam(stdcOptions);
end;

function THelpandmanualCommand.Edit: Boolean;
begin
  Result := EditHelpandmanual(Self);
end;

procedure THelpandmanualCommand.AddFile(const AFilename: string);
begin
  Values[stdcProjectPath] := AFilename;
end;

function THelpandmanualCommand.GetPreview: string;
var
  Format: Integer;
begin
  Format := StrToIntDef(Values[stdcOutputOpt], -1);
  Result := stdProjectPath + ' ' + Values[stdcProjectPath];
  if (Format >= 0) and (Format <= Ord(High(THelpFormat))) then
    Result := Result + sLineBreak + stdFormat + ' ' +
      HelpFormatNames[THelpFormat(Format)];
  if Values[stdcOutputFile] <> '' then
    Result := Result + sLineBreak + stdOutputfile + ' ' +
      Values[stdcOutputFile];
end;

function THelpandmanualCommand.GetFormat: THelpFormat;
var
  Number: Integer;
begin
  Number := StrToIntDef(GetText(stdcOutputOpt), -1);
  if (Number < 0) or (Number > Ord(High(THelpFormat))) then
    raise EToolError.CreateFmt(stdeFormat, [GetText(stdcOutputOpt)]);
  Result := THelpFormat(Number);
end;

// Empty if the project decides
function THelpandmanualCommand.GetOutput(const AProject: string): string;
begin
  Result := GetText(stdcOutputFile);
  // the project decides about the name, so it must be given for a result
  if (Result = '') and PluginResultWanted(ToolStudio) then
    if GetFormat = hfHtml then
      Result := ChangeFileExt(AProject, '\')
    else
      Result := ExtractFilePath(AProject);
  // relative paths start at the project
  if Result <> '' then
    Result := TPath.Combine(ExtractFilePath(AProject), Result);
  // only a folder
  if Result.EndsWith('\') or DirectoryExists(Result) then
    if GetFormat = hfHtml then
      Result := IncludeTrailingPathDelimiter(Result) + 'index.html'
    else
      Result := IncludeTrailingPathDelimiter(Result) +
        ChangeFileExt(ExtractFileName(AProject), HelpExtensions[GetFormat]);
end;

procedure THelpandmanualCommand.Run;
var
  Project, HelpProgram, Target, Arguments: string;
  ExitCode: Integer;
  Started: TDateTime;
begin
  ToolStudio.LogMessage(stdStartingBatch);
  Project := GetPath(stdcProjectPath);
  if not FileExists(Project) then
    raise EToolError.CreateFmt(stdeFileNotFound, [Project]);
  if (GetFormat = hfHlp) and not IsVersion3Or4(Project) then
    raise EToolError.Create(stdeWinHelp);
  HelpProgram := GetHelpProgram(Project);
  if not FileExists(HelpProgram) then
    raise EToolError.Create(stdErrNoHelpandmanualExec);

  Target := GetOutput(Project);
  Arguments := Quote(Project);
  // must be the first switch
  if not IsVersion3Or4(Project) then
    Arguments := Arguments + ' /stdout';
  Arguments := Arguments + ' ' + Switches[GetFormat];
  if Target <> '' then
  begin
    ForceDirectories(ExtractFilePath(ExpandFileName(Target)));
    Arguments := Arguments + '=' + Quote(Target);
  end;
  if Values[stdcOptions] <> '' then
    Arguments := Arguments + ' ' + ToolStudio.Variables.ReplaceVarsInString
      (Values[stdcOptions]);

  Started := Now;
  ExitCode := Start(HelpProgram, Arguments, ExtractFilePath(Project));
  if ToolCanceled then
    Exit;
  if ExitCode = ExitWarnings then
    ToolStudio.LogMessage(stdWarnings)
  else if ExitCode <> 0 then
    raise EToolError.CreateFmt(stdeExitCode, [ExitCode]);

  // An unknown switch or format does not change the exit code
  if Target = '' then
    Exit;
  if not IsNewFile(Target, Started) then
    raise EToolError.CreateFmt(stdeNoOutput, [Target]);
  SetPluginResult(ToolStudio, Target);
end;

{ THelpandmanualCommandCallback }

function THelpandmanualCommandCallback.CreateCommand: IDispatch;
begin
  Result := ICommand2(THelpandmanualCommand.CreateTool(EnglishText(@stdHelpandmanualCaption)));
end;

procedure THelpandmanualCommandCallback.SetCanceled(aCanceled: WordBool);
begin
  ToolCanceled := aCanceled;
end;

function THelpandmanualCommandCallback.GetIdentifier: WideString;
begin
  Result := IDHelpandmanualCommand;
end;

end.
