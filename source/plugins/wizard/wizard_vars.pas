(* -----------------------------------------------------------------------------
  Copyright (c) 2003-2026 Burkhard Schranz

This file is released under the MIT License. See the file LICENSE in the root
folder of this repository.
SPDX-License-Identifier: MIT

  The Original Code is: jvcsplugintemplate_Vars.pas

  The Initial Developer of the original code (JEDI VCS) is:
  Burkhard Schranz (burkhard.schranz@optimeas.de)

  Componentes and used code which is used in this code are explictly stated to
  be copyright of the respective author(s).

  Last Modified: see History

  Known Issues:
  -----------------------------------------------------------------------------

  Unit history:

  2011/09/25  BSchranz  - created

  ----------------------------------------------------------------------------- *)
unit wizard_vars;

interface

uses
  makestudio_TLB;

var
  MakeStudio: IJApplication;
  FCanceled: Boolean = False;

resourcestring
  struPluginName = 'Code Wizard';
  struPluginAuthor = 'Burkhard Schranz (burkhard.schranz@optimeas.de)';
  struPluginHint = 'Wizard to create Plugins';
  stCategory = 'System';
  strMenuPath = '&Extra\Code &Wizard';

const
  // Filenames of the templates

  // Delphi
  sPluginDpr = 'plugin.dpr';
  sActionTestPas = 'actiontest.pas';
  sActionTestDfm = 'actiontest.dfm';
  sActionsPas = 'actions.pas';
  sActionsDfm = 'actions.dfm';
  sEditPas = 'edit.pas';
  sEditDfm = 'edit.dfm';
  sModulePas = 'module.pas';
  sVarsPas = 'vars.pas';
  sTlbPas = 'makestudio_TLB.pas';

  sPluginDproj = 'plugin.dproj';

  // both
  sPluginCommands = 'plugin.commands';
  sCommandsExt = '.commands';

  // C#
  sPluginCsproj = 'plugin.csproj';
  sPluginCs = 'plugin.cs';
  sModuleCs = 'command.cs';
  sInterfacesCs = 'MakeStudio.cs';

  // ressource ID's
  sRESID_COMMANDS = 'COMMANDS_FILE';
  sRESID_CSPROJ_PLUGIN = 'CSPROJ_PLUGIN';
  sRESID_CS_PLUGIN = 'CS_PLUGIN';
  sRESID_CS_COMMAND = 'CS_COMMAND';
  sRESID_CS_INTERFACES = 'CS_INTERFACES';

  sRESID_DPROJ_PLUGIN = 'DPROJ_PLUGIN';
  sRESID_DPR_PLUGIN = 'DPR_PLUGIN';
  sRESID_PAS_ACTIONS = 'PAS_ACTIONS';
  sRESID_DFM_ACTIONS = 'DFM_ACTIONS';
  sRESID_PAS_ACTIONTEST = 'PAS_ACTIONTEST';
  sRESID_DFM_ACTIONTEST = 'DFM_ACTIONTEST';
  sRESID_PAS_EDIT = 'PAS_EDIT';
  sRESID_DFM_EDIT = 'DFM_EDIT';
  sRESID_PAS_MODULE = 'PAS_MODULE';
  sRESID_PAS_VARS = 'PAS_VARS';
  sRESID_PAS_TLB = 'PAS_TLB';

implementation

end.
