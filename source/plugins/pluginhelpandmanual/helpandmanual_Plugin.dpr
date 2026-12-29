(*-----------------------------------------------------------------------------
Copyright (c) 2003-2026 Burkhard Schranz

This file is released under the MIT License. See the file LICENSE in the root
folder of this repository.
SPDX-License-Identifier: MIT

The Original Code is: helpandmanual_MakeStudioPlugin.dpr

The Initial Developer of the original code (JEDI VCS) is:
  Jeremy Dünow (jeremy.duenow@optimeas.de)

Componentes and used code which is used in this code are explictly stated to
be copyright of the respective author(s).

Last Modified: see History

Known Issues:
-----------------------------------------------------------------------------

Unit history:

2005/06/01  JDuenow   - launched Help & Manual Module

-----------------------------------------------------------------------------*)

library helpandmanual_Plugin;

{$I jedi.inc}

uses
  SysUtils,
  Classes,
  gnugettext in '..\..\framework\gnugettext.pas',
  msLanguage in '..\..\framework\msLanguage.pas',
  makestudio_TLB in '..\..\framework\makestudio_TLB.pas',
  msPluginErrors in '..\..\framework\msPluginErrors.pas',
  msPluginResults in '..\..\framework\msPluginResults.pas',
  msPluginTool in '..\..\framework\msPluginTool.pas',
  ComServ,
  ActiveX,
  helpandmanual_Vars in 'helpandmanual_Vars.pas',
  helpandmanual_Actions in 'helpandmanual_Actions.pas' {Form3},
  helpandmanual_Actiontest in 'helpandmanual_Actiontest.pas' {Form2},
  helpandmanual_EditHelpandmanualModule in 'helpandmanual_EditHelpandmanualModule.pas' {FormHelpandmanualModuleEdit},
  helpandmanual_Module in 'helpandmanual_Module.pas';

{$E jpl}
{$R *.res}

procedure AfterAllPluginsLoaded;
begin
end;

//:Indentifies this DLL-Version
procedure MakeStudioPlugin; stdcall;
begin
end;

//:Get name of Plugin
procedure GetName(AName: PChar); stdcall;
begin
  StrCopy(AName, PChar(struPluginName));
end;

//:Get author of Plugin
procedure GetAuthor(AName: PChar); stdcall;
begin
  StrCopy(AName, PChar(struPluginAuthor));
end;

//:Get description of Plugin
procedure GetDescription(AName: PChar); stdcall;
begin
  StrCopy(AName, PChar(struPluginHint));
end;

//:List of Required plugins separeted by ";"
procedure GetRequiredPlugins(AName: PChar); stdcall;
begin
  StrCopy(AName, '');
end;

//:Register an initialize Plugin
function RegisterPlugin(AMakeStudioApp: IJApplication): Integer; stdcall;
var
  P: Picture;
begin
  Result := 0;
  MakeStudio := AMakeStudioApp;
  ToolStudio := AMakeStudioApp;
  with MakeStudio do
  begin
    try
      //Create form with actions and ModuleCallback
      Form3 := TForm3.Create(nil);


      //add actions
      {GetPictureFromImageList(Form3.ImageList1, Form3.acTestaction1.ImageIndex, P);
      MakeStudio.AddMenuAction(Form3.acTestaction1.Name,
                             Form3.acTestaction1.Caption,
                             Form3.acTestaction1.Hint,
                             P,
                             IActionCallback(Form3));}

      //add modules
      {compatibility
TDMakModuleType = (dmmtNone=0, dmmtNormalFile(Delphi32)=1, dmmtJVCS=2,
dmmtJVCSSync=3, dmmtPassolo=4, dmmtWise=5, dmmtMkdir=6);
      }
      GetPictureFromImageList(Form3.ImageList1, 2, P);
      //Name=testmodule;GUID=Implementation of Module, Image comes from Form3,
      //Extension=txt (could be more than one extension - spepareted by ;)
      //compatibility - 4
      //Callback for the Moduletype
      HelpandmanualCommandCallback := THelpandmanualCommandCallback.Create(nil);
      MakeStudio.AddCommandType(stdHelpandmanualMenuCaption, '', stdCategory, P, '.hmxz;.hmxp;.hm4;.hm3',
                             0, ICommandCallback(HelpandmanualCommandCallback));


      //Credits
      MakeStudio.AddCreditInfo(struPluginName + ' by ' + struPluginAuthor);

      //Additional Info
      //MakeStudio.AddAdditionalInfo(struPluginHint);

      //Variables
      MakeStudio.Variables.AddVar('helpandmanual_fVersion');
      MakeStudio.Variables.Values['helpandmanual_fVersion'] := stdcFVersion;
      MakeStudio.Variables.AddVar('helpandmanual_lVersion');
      MakeStudio.Variables.Values['helpandmanual_lVersion'] := stdcLVersion;

      // The names above stay English, Make Studio translates them.
      // Everything which is shown from now on is translated
      StartTranslation(LanguageDomain, (MakeStudio as IJApplication2).ApplicationLanguage);
    except
    end;
  end;
end;

//:UnRegister an finalize Plugin
function UnregisterPlugin: Integer; stdcall;
begin
  Result := 0;
  try
    Form3.Free;
    HelpandmanualCommandCallback.Free;
  except
  end;
end;

//:Version of plugin
function GetMinorVersion: Integer; stdcall;
begin
  Result := 0;
end;

//:Version of plugin
function GetMajorVersion: Integer; stdcall;
begin
  Result := 1;
end;

//:Return the GUID of the Plugins Options-DLG
function GetOptionsPageGUID: TGUID; stdcall;
begin
  Result := GUID_NULL;
end;

exports
  GetName,
  GetAuthor,
  GetDescription,
  GetRequiredPlugins,
  RegisterPlugin,
  UnregisterPlugin,
  GetMinorVersion,
  GetMajorVersion,
  AfterAllPluginsLoaded,
  GetOptionsPageGUID,
  MakeStudioPlugin;

begin

end.
