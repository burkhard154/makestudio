(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Texts and names of the plugin.
-----------------------------------------------------------------------------*)

unit passolo_Vars;

interface

uses
  makestudio_TLB;

var
  MakeStudio: IJApplication;

resourcestring
  struPluginName = 'Passolo Plugin';
  struPluginAuthor = 'Burkhard Schranz (burkhard.schranz@optimeas.de)';
  struPluginHint = 'Plugin for Passolo Localizer';
  stdCategory = 'Localization';

  stdPassoloCaption = 'Passolo localization project';
  stdProjectPath = 'Project:';
  stdCommands = 'Commands:';
  stdStartingBatch = 'Starting Passolo...';

  stdErrNoPassoloExec = 'Passolo was not found. Select the program in the dialog of the command';
  stdeFileNotFound = 'The Passolo project does not exist: %s';
  stdeExitCode = 'Passolo: %s (exit code %d)';
  stdeTranslationList = 'a translation list could not be updated';
  stdeSourceList = 'a source list could not be updated';
  stdeTargetFile = 'a translated file could not be created';
  stdeProject = 'the project was not found';
  stdeNoFreeLicense = 'no free license';
  stdeLicense = 'problem with the license';
  stdeUnknown = 'an error has occurred';

const
  stdcProjectPath = 'Filename';
  stdcCommands = 'Commands';

  // selected program in the registry
  stdcPluginKey = 'passolo';
  stdcProgramPath = 'ProgramPath';

  // First and latest supported version
  stdcFVersion = '5';
  stdcLVersion = '2022';

implementation

end.
