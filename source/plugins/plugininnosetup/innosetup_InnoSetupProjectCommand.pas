{------------------------------------------------------------------------------
The contents of this file are subject to the Mozilla Public License
Version 1.1 (the "License"); you may not use this file except in compliance
with the License. You may obtain a copy of the License at
http://www.mozilla.org/MPL/MPL-1.1.html

Software distributed under the License is distributed on an "AS IS" basis,
WITHOUT WARRANTY OF ANY KIND, either expressed or implied. See the License for
the specific language governing rights and limitations under the License.

The Original Code is: innosetup_InnoSetupProjectCommand.pas

The Initial Developer of the original code (JEDI Make) is:
  Burkhard Schranz (burkhard.schranz@optimeas.de)

Componentes and used code which is used in this code are explictly stated to
be copyright of the respective author(s).

Last Modified: see History

Known Issues:
-----------------------------------------------------------------------------

Unit history:

2005/09/10  BSchranz  - new unit
2005/09/12  USchuster - D5 fix and minor style cleaning

------------------------------------------------------------------------------}
unit innosetup_InnoSetupProjectCommand;

{$I jedi.inc}

{$IFDEF DELPHI6_UP}
  {$WARN SYMBOL_PLATFORM OFF}
{$ENDIF DELPHI6_UP}

interface

uses
  ComObj, ActiveX, StdVCL, Graphics, makestudio_TLB,
  Classes, Windows, Dialogs, Controls, SysUtils, JclSysInfo,
  ShellAPI, JclRegistry, JclFileUtils, msLanguage;

{**** Sample Code to register this command *******
var
 P: Picture;
      //--- add modules --------------------------------------------------------
      GetPictureFromImageList( <ImageList1>, 0, P);

      //Name=Inno Setup Project; Hint, Category
      //Extension=txt (could be more than one extension - separated by ;)
      //no compatibility - module did not exist before

      //Create and register Callback for the command type
      PluginInnoSetupProjectCallback := TPluginInnoSetupProjectCallback.Create(nil);
      MakeStudio.AddCommandType('Inno Setup Project', '', stCategory, P, 'txt', -1,
        ICommandCallback(PluginInnoSetupProjectCallback));
**** End Sample Code  *******}

type
  TPluginInnoSetupProject = class(TComponent, ICommand2, IExecCallback)
  private
    FProjectFile: string;
    FSetupFile: string; //path of the setup, from the output of the compiler
    FIsSetupFile: Boolean;
    FOutputFile: string;
    FOptions: string;
  protected
    function MeasureItem(Handle: Integer; BriefView: WordBool): Integer; safecall;
    function EditItem: WordBool; safecall;
    function ExecuteItem: WordBool; safecall;
    function DrawItem(Handle: Integer; Left: Integer; Top: Integer; Right: Integer;
      Bottom: Integer; Selected: WordBool; BriefView: WordBool; BkColor: OLE_COLOR): WordBool; safecall;
    procedure SetFilename(const Filename: WideString); safecall;
    function Get_Caption: WideString; safecall;
    procedure Set_Caption(const Value: WideString); safecall;
    function Get_ParamValues(const ParamName: WideString): WideString; safecall;
    procedure Set_ParamValues(const ParamName: WideString; const Value: WideString); safecall;
    function Get_ParamNames(Index: Integer): WideString; safecall;
    function Get_ParamCount: Integer; safecall;
    function Get_OwnerDraw: WordBool; safecall;
    function Get_PreviewText: WideString; safecall;
    function Notify(const Notification: WideString; Parameter: OleVariant): OleVariant; safecall;
    function Get_Properties: IDispatch; safecall;
    procedure CaptureOutput(const Line: WideString; var Aborted: WordBool); safecall;

    property Caption: WideString read Get_Caption write Set_Caption;
    property ParamValues[const ParamName: WideString]: WideString read Get_ParamValues write Set_ParamValues;
    property ParamNames[Index: Integer]: WideString read Get_ParamNames;
    property ParamCount: Integer read Get_ParamCount;
    property OwnerDraw: WordBool read Get_OwnerDraw;
    property PreviewText: WideString read Get_PreviewText;
    property Properties: IDispatch read Get_Properties;
  public
    constructor Create(AOwner: TComponent); override;
    function SafeCallException(ExceptObject: TObject; ExceptAddr: Pointer): HResult; override;
  end;

  //Callback to create an instance of the ICommand
  TPluginInnoSetupProjectCallback = class(TComponent, ICommandCallback)
    function CreateCommand: IDispatch; safecall;
    procedure SetCanceled(aCanceled: WordBool); safecall;
    function GetIdentifier: WideString; safecall;
  end;

var
  PluginInnoSetupProjectCallback: TPluginInnoSetupProjectCallback;

const
  IDPluginInnoSetupProject = 'innosetup.innosetup5.project';

function GetInnoSetupCompiler: string;
procedure LoadInnoSetupScript(aFilename: string);
procedure SetInnoSetupCompiler(Compiler: string);

implementation

uses
  ComServ, msPluginMessages, StrUtils, msPluginErrors, msPluginResults, innosetup_Vars, innosetup_InnoSetupProjectEdit, Forms;

const
  stdcSetupFileLine = 'Resulting Setup program filename is:'; //output of iscc.exe

//Path of iscc.exe - empty if this Inno Setup version is not installed
function FindInnoSetupCompiler(const AProgramFiles, AFolder: string): string;
begin
  Result := '';
  if AProgramFiles <> '' then
    Result := PathAddSeparator(PathAddSeparator(AProgramFiles) + AFolder) + stdcRegIsccExe;
  if not FileExists(Result) then
    Result := '';
end;

function GetInnoSetupCompiler: string;
begin
  Result := RegReadStringDef(HKCU, MakeStudio.ApplicationRegKey, stdcRegIsccExe, '');
  if Result = '' then  //not in Registry - use the newest installed version
    Result := FindInnoSetupCompiler(GetEnvironmentVariable('ProgramW6432'), stdcPathIscc7);
  if Result = '' then
    Result := FindInnoSetupCompiler(GetEnvironmentVariable('ProgramFiles(x86)'), stdcPathIscc7);
  if Result = '' then  //older versions have 32 bit
    Result := PathAddSeparator(PathAddSeparator(GetEnvironmentVariable('ProgramFiles(x86)'))
              + stdcPathIscc) + stdcRegIsccExe;
end;

procedure SetInnoSetupCompiler(Compiler: string);
begin
  RegWriteString(HKCU, MakeStudio.ApplicationRegKey, stdcRegIsccExe, Compiler);
end;


procedure LoadInnoSetupScript(aFilename: string);
begin
  ShellExecute(Application.Handle, 'OPEN', PChar(aFilename), '',
       PChar(ExtractFilePath(aFilename)), sw_ShowNormal);
end;

{ TPluginInnoSetupProjectCallback }

function TPluginInnoSetupProjectCallback.CreateCommand: IDispatch;
begin
  Result := ICommand2(TPluginInnoSetupProject.Create(nil));
end;

procedure TPluginInnoSetupProjectCallback.SetCanceled(aCanceled: WordBool);
begin
  FCanceled := aCanceled; //set by the server if the user press "Cancel" oder "Stop"
end;

function TPluginInnoSetupProjectCallback.GetIdentifier: WideString;
begin
  Result := IDPluginInnoSetupProject;
end;

{ TPluginInnoSetupProject }

constructor TPluginInnoSetupProject.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FProjectFile := '';
  FOutputFile := '';
  FOptions := '';
end;

function TPluginInnoSetupProject.EditItem: WordBool;
begin
  Result := False;
  with TFormEditInnoSetupProjectParams.Create(nil) do
  try
    edFilename.Text := FProjectFile;
    edOutputfilename.Text := FOutputFile;
    edOptions.Text := FOptions;
    if ShowModal = mrOk then
    begin
      FProjectFile := StringReplace( edFilename.Text, '"', '', [ rfReplaceAll, rfIgnoreCase]);
      FOutputFile := StringReplace( edOutputfilename.Text, '"', '', [ rfReplaceAll, rfIgnoreCase]);
      FOptions := edOptions.Text;
      Result := True;
    end;
  finally
    Free;
  end;
end;

function TPluginInnoSetupProject.SafeCallException(ExceptObject: TObject; ExceptAddr: Pointer): HResult;
begin
  Result := PluginSafeCallException(ExceptObject, ExceptAddr);
end;

//Removes the options for quiet mode. With them the compiler does not print the
//path of the setup. All other options remain unchanged
function RemoveQuietOptions(const AOptions: string): string;
var
  I, Start: Integer;
  Quoted: Boolean;
  Part: string;
begin
  Result := '';
  I := 1;
  while I <= Length(AOptions) do
  begin
    //spaces and the following option, which can contain spaces in quotes
    Start := I;
    while (I <= Length(AOptions)) and (AOptions[I] <= ' ') do
      Inc(I);
    Quoted := False;
    while (I <= Length(AOptions)) and (Quoted or (AOptions[I] > ' ')) do
    begin
      if AOptions[I] = '"' then
        Quoted := not Quoted;
      Inc(I);
    end;
    Part := Copy(AOptions, Start, I - Start);
    if not MatchText(StringReplace(Trim(Part), '"', '', [rfReplaceAll]),
      ['/q', '/qp', '-q', '-qp', '--quiet', '--quiet-progress']) then
      Result := Result + Part;
  end;
end;

function TPluginInnoSetupProject.ExecuteItem: WordBool;
var
  S, s1: string;
  CallbackIntf: IExecCallback;
begin
  FCanceled := False;
  Result := False;
  MakeStudio.LogMessage('*********************************************************');
  MakeStudio.LogMessage(strExecutingProject);
  MakeStudio.LogMessage(FProjectFile);
  MakeStudio.LogMessage('');

  //build command line
  S := '"'+ MakeStudio.Variables.ReplaceVarsInString(FProjectFile) +'"';
  if FOutputFile <> '' then
  begin
    s1 := MakeStudio.Variables.ReplaceVarsInString(FOutputFile);
    S := S + ' "/f' + ExtractFileName(s1) + '"' + ' "/o' +
         ExtractFilePath(s1) + '"';
    ForceDirectories(ExtractFilePath(s1));
  end;
  if FOptions <> '' then
  begin
    s1 := MakeStudio.Variables.ReplaceVarsInString(FOptions);
    if PluginResultWanted(MakeStudio) then
      s1 := RemoveQuietOptions(s1);
    S := S + ' ' + s1;
  end;

  if FileExists(GetInnoSetupCompiler) then
  begin
    FSetupFile := '';
    FIsSetupFile := False;
    Self.GetInterface(IExecCallback, CallbackIntf);
    Result := MakeStudio.ExecCmdLine(GetInnoSetupCompiler, S,
              ExtractFilePath(GetInnoSetupCompiler), CallbackIntf) = 0;
    if Result and (FSetupFile <> '') then
      SetPluginResult(MakeStudio, FSetupFile)
    else if not Result then
      SetPluginError(MakeStudio, 0, 'Inno Setup failed: ' + FProjectFile);
  end
  else
  begin
    MakeStudio.LogMessage(strErrorCompilerNotFound);
    SetPluginError(MakeStudio, 0, strErrorCompilerNotFound);
  end;
end;

function TPluginInnoSetupProject.MeasureItem(Handle: Integer; BriefView: WordBool): Integer;
begin
  Result := -1; //auto
end;

function TPluginInnoSetupProject.DrawItem(Handle: Integer; Left: Integer; Top: Integer; Right: Integer;
  Bottom: Integer; Selected: WordBool; BriefView: WordBool; BkColor: OLE_COLOR): WordBool;
begin
  Result := True; //auto
end;

procedure TPluginInnoSetupProject.SetFilename(const Filename: WideString);
begin
  FProjectFile := Filename;
end;

function TPluginInnoSetupProject.Get_Caption: WideString;
begin
  Result := Format(EnglishText(@strInnoSetupProject), [FProjectFile]);
end;

procedure TPluginInnoSetupProject.Set_Caption(const Value: WideString);
begin
  //nothing
end;

function TPluginInnoSetupProject.Get_ParamValues(const ParamName: WideString): WideString;
begin
  Result := '';
  if SameText(ParamName, sProjectFile) then
    Result := FProjectFile;
  if SameText(ParamName, sOutputFile) then
    Result := FOutputFile;
  if SameText(ParamName, sOptions) then
    Result := FOptions;
end;

procedure TPluginInnoSetupProject.Set_ParamValues(const ParamName: WideString; const Value: WideString);
begin
  if SameText(ParamName, sProjectFile) then
    FProjectFile := Value;
  if SameText(ParamName, sOutputFile) then
    FOutputFile := Value;
  if SameText(ParamName, sOptions) then
    FOptions := Value;
end;

function TPluginInnoSetupProject.Get_ParamNames(Index: Integer): WideString;
begin
  case Index of
    0: Result := sProjectFile;
    1: Result := sOutputFile;
    2: Result := sOptions;
  end;
end;

function TPluginInnoSetupProject.Get_ParamCount: Integer;
begin
  Result := 3;
end;

function TPluginInnoSetupProject.Get_OwnerDraw: WordBool;
begin
  Result := False;
end;

function TPluginInnoSetupProject.Get_PreviewText: WideString;
begin
  Result := Format(strPreviewText, [FOutputFile, FOptions]);
end;

function TPluginInnoSetupProject.Notify(const Notification: WideString; Parameter: OleVariant): OleVariant;
begin
  //nothing to do
  //for future purpose - e.g. active language changed
  Result := 0;
end;

function TPluginInnoSetupProject.Get_Properties: IDispatch;
begin
  //nothing to do
  //for future purpose - integration of an property inspector
  //and extended handling of command parameters/properties
  Result := nil;
end;

procedure TPluginInnoSetupProject.CaptureOutput(const Line: WideString;
  var Aborted: WordBool);
begin
  Aborted := FCanceled;
  MakeStudio.LogMessage(Line);
  AddToolMessage(MakeStudio, Line);
  //the path follows in the next line
  if FIsSetupFile then
    FSetupFile := Trim(Line);
  FIsSetupFile := Pos(stdcSetupFileLine, string(Line)) > 0;
end;

end.
