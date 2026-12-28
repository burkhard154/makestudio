object FormEditAiService: TFormEditAiService
  Left = 0
  Top = 0
  BorderStyle = bsDialog
  Caption = 'Add AI service'
  ClientHeight = 341
  ClientWidth = 520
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
    Width = 488
    Height = 26
    AutoSize = False
    Caption = 
      'The commands "Ask AI" and "Extract with AI" use this service. Yo' +
      'u need an account at the provider, or a program on this computer.'
    WordWrap = True
  end
  object lbProvider: TLabel
    Left = 16
    Top = 61
    Width = 80
    Height = 13
    Caption = '&Provider'
    FocusControl = cbProvider
  end
  object cbProvider: TComboBox
    Left = 120
    Top = 58
    Width = 384
    Height = 21
    Style = csDropDownList
    TabOrder = 0
    OnChange = cbProviderChange
    Items.Strings = (
      'Claude'
      'OpenAI'
      'Other or local, with the interface of OpenAI (for example Ollama)'
      'Other, with the interface of Claude')
  end
  object lbName: TLabel
    Left = 16
    Top = 92
    Width = 80
    Height = 13
    Caption = '&Name'
    FocusControl = edName
  end
  object edName: TEdit
    Left = 120
    Top = 89
    Width = 209
    Height = 21
    MaxLength = 50
    TabOrder = 1
  end
  object lbNameHint: TLabel
    Left = 341
    Top = 92
    Width = 150
    Height = 13
    Caption = 'Programs use this name'
  end
  object lbAddress: TLabel
    Left = 16
    Top = 123
    Width = 80
    Height = 13
    Caption = '&Address'
    FocusControl = edAddress
  end
  object edAddress: TEdit
    Left = 120
    Top = 120
    Width = 384
    Height = 21
    TabOrder = 2
    TextHint = 'http://localhost:11434/v1'
    OnChange = FieldChange
  end
  object lbModel: TLabel
    Left = 16
    Top = 154
    Width = 80
    Height = 13
    Caption = '&Model'
    FocusControl = edModel
  end
  object edModel: TEdit
    Left = 120
    Top = 151
    Width = 209
    Height = 21
    TabOrder = 3
    OnChange = FieldChange
  end
  object lbModelHint: TLabel
    Left = 341
    Top = 154
    Width = 160
    Height = 13
    Caption = 'Empty'
  end
  object cbKey: TCheckBox
    Left = 16
    Top = 184
    Width = 100
    Height = 17
    Caption = '&Key'
    TabOrder = 4
    OnClick = FieldChange
  end
  object edKey: TEdit
    Left = 120
    Top = 182
    Width = 209
    Height = 21
    PasswordChar = '*'
    TabOrder = 5
  end
  object lbKeyHint: TLabel
    Left = 341
    Top = 185
    Width = 160
    Height = 13
    Caption = 'Empty'
  end
  object cbShow: TCheckBox
    Left = 120
    Top = 211
    Width = 209
    Height = 17
    Caption = '&Show key'
    TabOrder = 6
    OnClick = cbShowClick
  end
  object lbPrivacy: TLabel
    Left = 16
    Top = 242
    Width = 488
    Height = 42
    AutoSize = False
    Caption = 'Privacy'
    ShowAccelChar = False
    WordWrap = True
  end
  object btOk: TButton
    Left = 16
    Top = 300
    Width = 75
    Height = 25
    Caption = 'Ok'
    TabOrder = 7
    Default = True
    ModalResult = 1
    OnClick = btOkClick
  end
  object btCancel: TButton
    Left = 96
    Top = 300
    Width = 75
    Height = 25
    Caption = 'Cancel'
    TabOrder = 8
    Cancel = True
    ModalResult = 2
  end
end
