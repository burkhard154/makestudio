(*-----------------------------------------------------------------------------
The contents of this file are subject to the Mozilla Public License
Version 1.1 (the "License"); you may not use this file except in compliance
with the License. You may obtain a copy of the License at
http://www.mozilla.org/MPL/MPL-1.1.html

Software distributed under the License is distributed on an "AS IS" basis,
WITHOUT WARRANTY OF ANY KIND, either expressed or implied. See the License for
the specific language governing rights and limitations under the License.

The Original Code is: jvcsplugintemplate_Edit.pas

The Initial Developer of the original code (JEDI VCS) is:
  Burkhard Schranz (burkhard.schranz@optimeas.de)

Componentes and used code which is used in this code are explictly stated to
be copyright of the respective author(s).

Last Modified: see History

Known Issues:
-----------------------------------------------------------------------------

Unit history:

2005/01/08  BSchranz  - Plugin template created
2005/02/15  USchuster - preparations for check in and modified for Wizard

-----------------------------------------------------------------------------*)
unit delphi32_SpecialSettingsEdit;

interface

uses
  Windows, Messages, SysUtils, Classes, Graphics, Controls, Forms,
  Dialogs, StdCtrls, delphi32_SpecialSettingsCommand, delphi32_Vars, msLanguage;

type
  TFormEditSpecialSettingsParams = class(TLocalizedForm)
    Button1: TButton;
    Button2: TButton;
    cbOperation: TComboBox;
    Label1: TLabel;
    cbVars: TComboBox;
    Label2: TLabel;
    procedure FormCreate(Sender: TObject);
  private
    { Private-Deklarationen }
  public
    { Public-Deklarationen }
  end;

implementation

uses makestudio_TLB;

{$R *.dfm}

procedure TFormEditSpecialSettingsParams.FormCreate(Sender: TObject);
var i:Integer;
    k:TGetVarOperationType;
begin
  cbVars.Clear;

  for i:=0 to MakeStudio.Variables.Count-1 do
    cbVars.Items.Add( MakeStudio.Variables.Names[ i]);

  cbOperation.Clear;
  for k:=otBPLDir to High( stGetVarActions) do
    cbOperation.Items.Add(TranslateText(stGetVarActions[ k]));
end;

end.
