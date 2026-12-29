(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Texts and names of the plugin.
-----------------------------------------------------------------------------*)

unit helpandmanual_Vars;

interface

uses
  makestudio_TLB;

var
  MakeStudio: IJApplication;

resourcestring
  struPluginName = 'Help & Manual Plugin';
  struPluginAuthor = 'Burkhard Schranz (burkhard.schranz@optimeas.de)';
  struPluginHint = 'Plugin for Help & Manual';
  stdCategory = 'Documentation';

  stdHelpandmanualCaption = 'Help & Manual Project';
  stdHelpandmanualMenuCaption = 'Help & Manual Project';
  stdProjectPath = 'Project:';
  stdFormat = 'Format:';
  stdOutputfile = 'Output:';
  stdStartingBatch = 'Help & Manual started...';
  stdWarnings = 'Help & Manual has finished with warnings';

  stdeFileNotFound = 'The Help & Manual project does not exist: %s';
  stdErrNoHelpandmanualExec = 'Help & Manual was not found. Select the program in the dialog of the command';
  stdeFormat = 'Unknown format: %s';
  stdeWinHelp = 'Help & Manual does not create WinHelp files (hlp) any more, use another format';
  stdeExitCode = 'Help & Manual has reported errors (exit code %d)';
  stdeNoOutput = 'Help & Manual has not created the file: %s';

const
  stdcProjectPath = 'Filename';
  stdcOutputFile = 'Outputfile';
  stdcOutputOpt = 'OutputOpt';
  stdcOptions = 'Options';

  // selected program in the registry
  stdcPluginKey = 'help_manual';
  stdcCompilerPath = 'CompilerPath';

  // First and latest supported version
  stdcFVersion = '3';
  stdcLVersion = '10';

implementation

end.
