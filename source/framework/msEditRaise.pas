(*-----------------------------------------------------------------------------
Make Studio - https://github.com/burkhard154/makestudio
Copyright (c) 2026 Burkhard Schranz
Released under the MIT License, see LICENSE.

Dialog for the command "raise error"
-----------------------------------------------------------------------------*)

unit msEditRaise;

interface

uses
  System.SysUtils, System.Classes, Vcl.Controls, Vcl.Forms, Vcl.StdCtrls,
  msErrorHandling, msLanguage;

type
  TFormEditRaise = class(TLocalizedForm)
    lbMessage: TLabel;
    edMessage: TEdit;
    lbHint: TLabel;
    lbCode: TLabel;
    edCode: TEdit;
    btOk: TButton;
    btCancel: TButton;
  end;

function DlgEditRaise(M: TRaiseCommand): Boolean;

implementation

{$R *.dfm}

function DlgEditRaise(M: TRaiseCommand): Boolean;
var
  Form: TFormEditRaise;
begin
  Form := TFormEditRaise.Create(nil);
  try
    Form.edMessage.Text := M.ErrorMessage;
    Form.edCode.Text := IntToStr(M.ErrorCode);
    Result := Form.ShowModal = mrOk;
    if Result then
    begin
      M.ErrorMessage := Trim(Form.edMessage.Text);
      M.ErrorCode := StrToIntDef(Form.edCode.Text, DefaultErrorCode);
      if M.ErrorCode = 0 then
        M.ErrorCode := DefaultErrorCode;
    end;
  finally
    Form.Free;
  end;
end;

end.
