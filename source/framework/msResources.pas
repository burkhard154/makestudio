(*
 ***************************************************************************
 MakeStudio
 written by Burkhard Schranz
 Copyright (c) 2003-2026 Burkhard Schranz

 The contents of this file are subject to the Mozilla Public License
 Version 1.1 (the "License"); you may not use this file except in compliance
 with the License. You may obtain a copy of the License at
 http://www.mozilla.org/MPL/MPL-1.1.html

 Software distributed under the License is distributed on an "AS IS" basis,
 WITHOUT WARRANTY OF ANY KIND, either expressed or implied. See the License for
 the specific language governing rights and limitations under the License.

 Contains contributions by Uwe Schuster (see history).
 SPDX-License-Identifier: MPL-1.1

Last Modified: see History

Known Issues:
-----------------------------------------------------------------------------

Unit history:

2003/11/22  BSchranz  - 1st Migrationstep from DMAK code to MakeStudio
2005/01/02  BSchranz  - Migration to MakeStudio with external plugins
2005/02/04  USchuster - preparations for check in
2005/02/09  BSchranz  - Added Copy, Past, Docking, Debugging
2005/04/09  BSchranz  - Translated to englisch

-----------------------------------------------------------------------------*)

unit msResources;

{$I jedi.inc}

interface

resourcestring
  tecs_MissingDLLFunction = 'Missing DLL-Function %s in Module %s';
  sttwr_StrNoFunctionReturn = 'No return value for function';
  sttwr_LoadingPlugin = 'Loading Plugin %s...';
  tecs_CannotLoadRequiredPlugin = 'Necessary Plugin %s could not be loaded!';
  tecs_ErrorLoadingPlugin = 'Plungin %s could not be loaded';
  tecs_ErrorLoadingPluginClass = 'Classname = %s';
  tecs_NoAppInterface = 'Application Interface could not be created';
  tecs_PluginsAlreadyRegistered = 'Plugins already registered!';

  {$IFDEF ADDITIVE}
  rsOpenSaveFileFilter   = 'D-Make Files (*.dmk)|*.dmk|JVCS-Make Files (*.jmk)|*.jmk';
  {$ELSE}
  rsOpenSaveFileFilter   = 'Make Studio Files (*.jmk)|*.jmk';
  {$ENDIF ADDITIVE}

  stCloseQuery = 'Do you want to save your changes?';
  stSaveFile = 'To proceed this operation the actual program has to be saved!';
  stErrorCreatingSchedulerTask = 'This task could not be performed - no scheduled task created!';
  stErrorFillingSchedulerTask = 'This task could not be performed - Task created but not initialized!';
  stSchedulerTaskCreated = 'Task created an initialized!'#10#13+
                           'You will find this file typically in %systemroot%\tasks';
  stErrAddCommand = 'Error adding the command "%s"';


  stNoEdit    = 'This Item has not functionality';
  stdSetVariableCaption = 'Set variable';
  stdSaveLogCaption = 'Save logbook';
  stdIncludeCaption = 'Include';
  stdSetVariableLog = 'Variable "%s" set to "%s"...';
  stdErrSetVariableLog = 'ERROR: Variable "%s" could not be set to "%s"!';
  stdDoSaveLog = 'Save logbook in "%s"...';

  stSystemCategory = 'System';

  stCaption = 'Make Studio';
  stApplicationTitle = 'Make Studio';
  stdCmdLineWelcome = 'Make Studio';

  stdCmdLoadedPlugins = 'Loaded Plugins:'#10#13+
                        '-----------------' ;
  stdCmdLineHelp = 'Syntax: ms <Dateiname>';
  stdCmdLineCopyright =
    'The contents of this file are subject to the Mozilla Public License'#10#13+
    'Version 1.1 (the "License"); you may not use this file except in compliance'#10#13+
    'with the License. You may obtain a copy of the License at'#10#13+
    'http://www.mozilla.org/MPL/MPL-1.1.html';

  strhHelpWelcomePage = 'Welcome to optiMEAS Make Studio Help';

const
  stcMakeStudio = 'MakeStudio';

  stcDefaultDesktopFile = 'ddefault.ini';
  stcRunDesktopFile = 'drun.ini';
  stcDebugDesktopFile = 'ddebug.ini';
  tvar_HelpPath = 'HelpPath';
  stHelpPath = 'Help';
  sHHPFilename = 'makestudio.hhp';
  sCHMFilename = 'makestudio.chm';

implementation

end.
