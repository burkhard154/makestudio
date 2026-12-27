object FormEditSecret: TFormEditSecret
  Left = 0
  Top = 0
  BorderStyle = bsDialog
  Caption = 'Secret'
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
    Width = 100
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
  object lbSecretName: TLabel
    Left = 16
    Top = 64
    Width = 100
    Height = 13
    Caption = 'Name of the stored &password'
    FocusControl = edSecretName
  end
  object lbSecretHint: TLabel
    Left = 240
    Top = 83
    Width = 209
    Height = 13
    Caption = 'Empty: name of the variable'
    ShowAccelChar = False
  end
  object lbUser: TLabel
    Left = 16
    Top = 112
    Width = 100
    Height = 13
    Caption = 'Variable for the &user name'
    FocusControl = edUser
  end
  object lbUserHint: TLabel
    Left = 240
    Top = 131
    Width = 209
    Height = 13
    Caption = 'Can be empty'
    ShowAccelChar = False
  end
  object lbDescription: TLabel
    Left = 16
    Top = 160
    Width = 53
    Height = 13
    Caption = 'D&escription'
    FocusControl = edDescription
  end
  object lbStore: TLabel
    Left = 16
    Top = 244
    Width = 313
    Height = 52
    AutoSize = False
    ShowAccelChar = False
    WordWrap = True
  end
  object edVarname: TEdit
    Left = 16
    Top = 32
    Width = 209
    Height = 21
    TabOrder = 0
    OnChange = NameChange
  end
  object edSecretName: TEdit
    Left = 16
    Top = 80
    Width = 209
    Height = 21
    TabOrder = 1
    OnChange = NameChange
  end
  object edUser: TEdit
    Left = 16
    Top = 128
    Width = 209
    Height = 21
    TabOrder = 2
  end
  object edDescription: TEdit
    Left = 16
    Top = 176
    Width = 433
    Height = 21
    TabOrder = 3
  end
  object cbOptional: TCheckBox
    Left = 16
    Top = 208
    Width = 433
    Height = 17
    Caption = 'Op&tional, the variable is empty if the password is missing'
    TabOrder = 4
    OnClick = NameChange
  end
  object btStore: TButton
    Left = 344
    Top = 244
    Width = 105
    Height = 25
    Caption = '&Store...'
    TabOrder = 5
    OnClick = btStoreClick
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
