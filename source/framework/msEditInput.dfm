object FormEditInput: TFormEditInput
  Left = 0
  Top = 0
  BorderStyle = bsDialog
  Caption = 'Input'
  ClientHeight = 361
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
  object lbVarname: TLabel
    Left = 16
    Top = 16
    Width = 89
    Height = 13
    Caption = '&Name of the variable'
    FocusControl = edVarname
  end
  object lbHint: TLabel
    Left = 240
    Top = 35
    Width = 209
    Height = 13
    Caption = 'Use it in the commands as %NAME%'
    ShowAccelChar = False
  end
  object lbDescription: TLabel
    Left = 16
    Top = 64
    Width = 53
    Height = 13
    Caption = 'D&escription'
    FocusControl = edDescription
  end
  object lbType: TLabel
    Left = 16
    Top = 116
    Width = 24
    Height = 13
    Caption = '&Type'
    FocusControl = cbType
  end
  object lbValues: TLabel
    Left = 16
    Top = 166
    Width = 300
    Height = 13
    Caption = '&Possible values, one per line. Empty: all values are possible'
    FocusControl = mmValues
  end
  object edVarname: TEdit
    Left = 16
    Top = 32
    Width = 209
    Height = 21
    TabOrder = 0
  end
  object edDescription: TEdit
    Left = 16
    Top = 80
    Width = 433
    Height = 21
    TabOrder = 1
  end
  object cbType: TComboBox
    Left = 16
    Top = 132
    Width = 209
    Height = 21
    Style = csDropDownList
    TabOrder = 2
    OnChange = SettingClick
    Items.Strings = (
      'Text'
      'Whole number'
      'true or false'
      'File'
      'Folder'
      'Text with several lines')
  end
  object cbDefault: TCheckBox
    Left = 240
    Top = 114
    Width = 209
    Height = 17
    Caption = '&Default value'
    TabOrder = 3
    OnClick = SettingClick
  end
  object edDefault: TEdit
    Left = 240
    Top = 132
    Width = 209
    Height = 21
    TabOrder = 4
  end
  object mmValues: TMemo
    Left = 16
    Top = 182
    Width = 433
    Height = 121
    ScrollBars = ssBoth
    TabOrder = 5
    WantReturns = True
    WordWrap = False
  end
  object btOk: TButton
    Left = 16
    Top = 320
    Width = 75
    Height = 25
    Caption = 'Ok'
    Default = True
    ModalResult = 1
    TabOrder = 6
    OnClick = btOkClick
  end
  object btCancel: TButton
    Left = 96
    Top = 320
    Width = 75
    Height = 25
    Cancel = True
    Caption = 'Cancel'
    ModalResult = 2
    TabOrder = 7
  end
end
