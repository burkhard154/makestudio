object FormEditRaise: TFormEditRaise
  Left = 0
  Top = 0
  BorderStyle = bsDialog
  Caption = 'Raise error'
  ClientHeight = 177
  ClientWidth = 465
  Color = clBtnFace
  Font.Charset = DEFAULT_CHARSET
  Font.Color = clWindowText
  Font.Height = -11
  Font.Name = 'Tahoma'
  Font.Style = []
  Position = poMainFormCenter
  PixelsPerInch = 96
  TextHeight = 13
  object lbMessage: TLabel
    Left = 16
    Top = 16
    Width = 42
    Height = 13
    Caption = 'Message'
  end
  object lbHint: TLabel
    Left = 16
    Top = 58
    Width = 433
    Height = 32
    AutoSize = False
    Caption = 'Variables can be used, for example %ErrorMessage%. Leave the message empty after "except" to raise the current error again.'
    WordWrap = True
  end
  object lbCode: TLabel
    Left = 16
    Top = 100
    Width = 51
    Height = 13
    Caption = 'Error code'
  end
  object edMessage: TEdit
    Left = 16
    Top = 32
    Width = 433
    Height = 21
    TabOrder = 0
  end
  object edCode: TEdit
    Left = 88
    Top = 97
    Width = 65
    Height = 21
    TabOrder = 1
    NumbersOnly = True
  end
  object btOk: TButton
    Left = 16
    Top = 136
    Width = 75
    Height = 25
    Caption = 'Ok'
    Default = True
    ModalResult = 1
    TabOrder = 2
  end
  object btCancel: TButton
    Left = 96
    Top = 136
    Width = 75
    Height = 25
    Cancel = True
    Caption = 'Cancel'
    ModalResult = 2
    TabOrder = 3
  end
end
