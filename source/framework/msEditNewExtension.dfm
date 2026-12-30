object FormNewExtension: TFormNewExtension
  Left = 0
  Top = 0
  BorderStyle = bsDialog
  Caption = 'New Extension'
  ClientHeight = 225
  ClientWidth = 465
  Color = clBtnFace
  Font.Charset = DEFAULT_CHARSET
  Font.Color = clWindowText
  Font.Height = -11
  Font.Name = 'Tahoma'
  Font.Style = []
  Position = poMainFormCenter
  OnCreate = FormCreate
  PixelsPerInch = 96
  TextHeight = 13
  object lbInfo: TLabel
    Left = 16
    Top = 16
    Width = 433
    Height = 30
    AutoSize = False
    Caption =
      'Creates a folder with a working example: a command which counts the lines ' +
      'of a text file. Afterwards you change it for your own purpose.'
    WordWrap = True
  end
  object lbName: TLabel
    Left = 16
    Top = 64
    Width = 27
    Height = 13
    Caption = '&Name'
    FocusControl = edName
  end
  object lbFolder: TLabel
    Left = 16
    Top = 95
    Width = 30
    Height = 13
    Caption = '&Folder'
    FocusControl = edFolder
  end
  object lbFolderHint: TLabel
    Left = 120
    Top = 116
    Width = 329
    Height = 28
    AutoSize = False
    WordWrap = True
  end
  object lbLanguage: TLabel
    Left = 16
    Top = 154
    Width = 47
    Height = 13
    Caption = '&Language'
    FocusControl = cbLanguage
  end
  object edName: TEdit
    Left = 120
    Top = 60
    Width = 200
    Height = 21
    TabOrder = 0
    Text = 'textfile'
  end
  object edFolder: TEdit
    Left = 120
    Top = 91
    Width = 300
    Height = 21
    TabOrder = 1
    OnChange = edFolderChange
  end
  object btBrowse: TButton
    Left = 424
    Top = 91
    Width = 25
    Height = 21
    Caption = '...'
    TabOrder = 2
    OnClick = btBrowseClick
  end
  object cbLanguage: TComboBox
    Left = 120
    Top = 150
    Width = 200
    Height = 21
    Style = csDropDownList
    TabOrder = 3
  end
  object btOk: TButton
    Left = 16
    Top = 184
    Width = 75
    Height = 25
    Caption = 'Create'
    Default = True
    ModalResult = 1
    TabOrder = 4
    OnClick = btOkClick
  end
  object btCancel: TButton
    Left = 96
    Top = 184
    Width = 75
    Height = 25
    Cancel = True
    Caption = 'Cancel'
    ModalResult = 2
    TabOrder = 5
  end
end
