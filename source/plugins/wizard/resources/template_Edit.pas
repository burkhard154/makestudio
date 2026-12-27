unit %MODULEIDENT%;

interface

uses
  Windows, Messages, SysUtils, Classes, Graphics, Controls, Forms,
  Dialogs, StdCtrls;

type
  TFormEdit%COMMANDCOMPONENTNAME% = class(TForm)
    Edit1: TEdit;
    Label1: TLabel;
    Button1: TButton;
    Button2: TButton;
  private
    { Private-Deklarationen }
  public
    { Public-Deklarationen }
  end;

var
  FormEdit%COMMANDCOMPONENTNAME%: TFormEdit%COMMANDCOMPONENTNAME%;

implementation

{$R *.dfm}

end.
