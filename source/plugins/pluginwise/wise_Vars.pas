(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Texts and names of the plugin.
-----------------------------------------------------------------------------*)

unit wise_Vars;

interface

uses
  makestudio_TLB;

var
  MakeStudio: IJApplication;

resourcestring
  struPluginName = 'Wise Installer Plugin';
  struPluginAuthor = 'Burkhard Schranz (burkhard.schranz@optimeas.de)';
  struPluginHint = 'Plugin for Wise Installer';
  stdCategory = 'Installation';

  stdWiseCaption = 'Wise installation project';
  stdOutputDir = 'Output folder:';
  stdProjects = 'Projects:';
  stdStartingBatch = 'Starting Wise...';
  stdMoved = 'Moved "%s" to "%s"';
  stdOtherProgram = '"%s" does not exist, using "%s"';

  stdErrNoWiseExec = 'The Wise program was not found. Enter its path in the dialog of the command';
  stdErrNoProjects = 'No Wise installation project entered';
  stdeFileNotFound = 'The Wise project does not exist: %s';
  stdeFolder = 'The folder cannot be created: %s';
  stdeExitCode = 'Wise has reported an error (exit code %d): %s';
  stdeNoSetup = 'Wise has not created the file: %s';

const
  stdcExecPath = 'ExecName';
  stdcOutputDir = 'OutputDir';
  stdcOptions = 'Options';
  stdcProjectCount = 'ProjectsCount';
  stdcProjects = 'Project%d';

  // First and latest supported version
  stdcFVersion = '8';
  stdcLVersion = '10';

implementation

end.
