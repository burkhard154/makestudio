object FormStoreSecret: TFormStoreSecret
  Left = 0
  Top = 0
  BorderStyle = bsDialog
  Caption = 'Store password'
  ClientHeight = 249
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
  object lbInfo: TLabel
    Left = 16
    Top = 16
    Width = 433
    Height = 26
    ShowAccelChar = False
    WordWrap = True
  end
  object pnFields: TPanel
    Left = 0
    Top = 58
    Width = 465
    Height = 171
    BevelOuter = bvNone
    TabOrder = 0
    object lbName: TLabel
      Left = 16
      Top = 3
      Width = 27
      Height = 13
      Caption = '&Name'
      FocusControl = edName
    end
    object lbUser: TLabel
      Left = 16
      Top = 34
      Width = 51
      Height = 13
      Caption = '&User name'
      FocusControl = edUser
    end
    object lbUserHint: TLabel
      Left = 344
      Top = 34
      Width = 69
      Height = 13
      Caption = 'Can be empty'
    end
    object lbPassword: TLabel
      Left = 16
      Top = 65
      Width = 46
      Height = 13
      Caption = '&Password'
      FocusControl = edPassword
    end
    object edName: TEdit
      Left = 120
      Top = 0
      Width = 209
      Height = 21
      MaxLength = 200
      TabOrder = 0
    end
    object edUser: TEdit
      Left = 120
      Top = 31
      Width = 209
      Height = 21
      TabOrder = 1
    end
    object edPassword: TEdit
      Left = 120
      Top = 62
      Width = 209
      Height = 21
      PasswordChar = '*'
      TabOrder = 2
    end
    object cbShow: TCheckBox
      Left = 120
      Top = 93
      Width = 209
      Height = 17
      Caption = '&Show password'
      TabOrder = 3
      OnClick = cbShowClick
    end
    object btOk: TButton
      Left = 16
      Top = 130
      Width = 75
      Height = 25
      Caption = 'Ok'
      Default = True
      ModalResult = 1
      TabOrder = 4
      OnClick = btOkClick
    end
    object btCancel: TButton
      Left = 96
      Top = 130
      Width = 75
      Height = 25
      Cancel = True
      Caption = 'Cancel'
      ModalResult = 2
      TabOrder = 5
    end
  end
end
