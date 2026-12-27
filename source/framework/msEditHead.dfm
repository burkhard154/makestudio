object FormEditHead: TFormEditHead
  Left = 0
  Top = 0
  BorderStyle = bsDialog
  Caption = 'Description'
  ClientHeight = 145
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
  object lbValue: TLabel
    Left = 16
    Top = 16
    Width = 26
    Height = 13
    Caption = 'Value'
    FocusControl = edValue
  end
  object lbHint: TLabel
    Left = 16
    Top = 58
    Width = 433
    Height = 32
    AutoSize = False
    WordWrap = True
  end
  object edValue: TEdit
    Left = 16
    Top = 32
    Width = 404
    Height = 21
    TabOrder = 0
  end
  object btBrowse: TButton
    Left = 424
    Top = 32
    Width = 25
    Height = 21
    Caption = '...'
    TabOrder = 1
    OnClick = btBrowseClick
  end
  object btOk: TButton
    Left = 16
    Top = 104
    Width = 75
    Height = 25
    Caption = 'Ok'
    Default = True
    ModalResult = 1
    TabOrder = 2
    OnClick = btOkClick
  end
  object btCancel: TButton
    Left = 96
    Top = 104
    Width = 75
    Height = 25
    Cancel = True
    Caption = 'Cancel'
    ModalResult = 2
    TabOrder = 3
  end
end
