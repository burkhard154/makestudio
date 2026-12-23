(*-----------------------------------------------------------------------------
Copyright (c) 2003-2026 Burkhard Schranz

This file is released under the MIT License. See the file LICENSE in the root
folder of this repository.
SPDX-License-Identifier: MIT

The Original Code is: helpandmanual_Vars.pas

The Initial Developer of the original code (JEDI VCS) is:
  Jeremy Dünow (jeremy.duenow@optimeas.de)

Componentes and used code which is used in this code are explictly stated to
be copyright of the respective author(s).

Last Modified: see History

Known Issues:
-----------------------------------------------------------------------------

Unit history:

2005/06/01  JDuenow   - launched Help & Manual Module
2005/09/07  BSchranz  - translated to english

-----------------------------------------------------------------------------*)

unit helpandmanual_Vars;

{$I jedi.inc}

interface

uses
  makestudio_TLB, Windows;

var
  MakeStudio: IJApplication;
  Canceled: Boolean = False;


resourcestring
  struPluginName   = 'Help & Manual Plugin';
  struPluginAuthor = 'Jeremy Dünow (jeremy.duenow@optimeas.de)';
  struPluginHint   = 'Plugin for Help & Manual';

resourcestring
  stdBreak = '****************************************************************';

const
  iDefaultIndent = 2;

resourcestring
  stdHelpandmanualCaption      = 'Help & Manual Project';
  stdHelpandmanualMenuCaption  = 'Help & Manual Project';
  stdProjectPath               = 'Help & Manual Project files:';
  stdOutputfile                = 'Output filename:';
  stdStartingBatch             = 'Help & Manual started...';

  stdErrNoHelpandmanualExec = 'Help & Manual program file not found!';
  stdCategory               = 'Documentation';
  stdeFileNotFound          = 'ERROR: Help & Manual File "%s" not found!';

const
  stdcProjectPath           = 'Filename';
  stdcOutputFile            = 'Outputfile';
  stdcOutputOpt             = 'OutputOpt';

  //First & Latest Supported Help & Manual Version
  stdcFVersion              = 'Unknown';
  stdcLVersion              = '3.6.0.1062';

implementation

end.
