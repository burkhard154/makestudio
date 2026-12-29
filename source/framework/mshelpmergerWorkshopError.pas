(*-----------------------------------------------------------------------------
Copyright (c) 2003-2026 Burkhard Schranz

This file is released under the MIT License. See the file LICENSE in the root
folder of this repository.
SPDX-License-Identifier: MIT

The Original Code is: msProgram.pas

The Initial Developer of the original code (JEDI VCS) is:
  Burkhard Schranz (burkhard.schranz@optimeas.de)

Componentes and used code which is used in this code are explictly stated to
be copyright of the respective author(s).

Last Modified: see History

Known Issues:
-----------------------------------------------------------------------------

Unit history:                                                                                    }

2006/05/28  BSchranz  - Help Merger Added

-----------------------------------------------------------------------------*)
unit mshelpmergerWorkshopError;

interface
{$I jedi.inc}

uses
  Windows, Messages, SysUtils,
  {$IFDEF DELPHI6_UP}
  Variants, Types,
  {$ENDIF DELPHI6_UP}
  Classes, Graphics, Controls, Forms,
  Dialogs, StdCtrls, ShellApi, JvExControls, JvLinkLabel, msLanguage;

type
  TFormHelpWorkshopError = class(TLocalizedForm)
    GroupBox1: TGroupBox;
    StaticText1: TStaticText;
    btOk: TButton;
    Label1: TLabel;
    procedure Label1Click(Sender: TObject);
  private
    { Private-Deklarationen }
  public
    { Public-Deklarationen }
  end;

procedure DlgHelpWorkshopNotInstalled;

implementation

{$R *.dfm}

procedure DlgHelpWorkshopNotInstalled;
begin
  with TFormHelpWorkshopError.Create(nil) do
  try
    ShowModal;
  finally
    Free;
  end;
end;

procedure TFormHelpWorkshopError.Label1Click(Sender: TObject);
begin
  ShellExecute(0, 'open',
    'https://www.helpandmanual.com/downloads_mscomp.html',
    nil, nil, SW_SHOWNORMAL);
end;

end.
