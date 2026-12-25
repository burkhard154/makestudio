object FormEditForEach: TFormEditForEach
  Left = 0
  Top = 0
  BorderStyle = bsDialog
  Caption = 'For each'
  ClientHeight = 401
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
    Width = 151
    Height = 13
    Caption = 'Variable for the current entry'
  end
  object lbHint: TLabel
    Left = 240
    Top = 35
    Width = 209
    Height = 13
    Caption = 'Use it in the commands as %NAME%'
  end
  object lbPath: TLabel
    Left = 32
    Top = 299
    Width = 417
    Height = 13
    Caption = 'Wildcards are possible, for example C:\Projects\*.dpr'
  end
  object cbVarname: TComboBox
    Left = 16
    Top = 32
    Width = 209
    Height = 21
    TabOrder = 0
  end
  object cbAppend: TCheckBox
    Left = 240
    Top = 34
    Width = 209
    Height = 17
    Caption = 'Add to the current entries'
    TabOrder = 12
    Visible = False
  end
  object rbVariable: TRadioButton
    Left = 16
    Top = 72
    Width = 433
    Height = 17
    Caption = 'Lines of a variable'
    TabOrder = 1
    OnClick = SourceClick
  end
  object cbVariable: TComboBox
    Left = 32
    Top = 92
    Width = 193
    Height = 21
    TabOrder = 2
  end
  object rbList: TRadioButton
    Left = 16
    Top = 128
    Width = 433
    Height = 17
    Caption = 'List, one entry per line. Quotes keep spaces: " a ", empty entry: ""'
    TabOrder = 3
    OnClick = SourceClick
  end
  object mmList: TMemo
    Left = 32
    Top = 148
    Width = 417
    Height = 89
    ScrollBars = ssBoth
    TabOrder = 4
    WantReturns = True
    WordWrap = False
  end
  object rbFiles: TRadioButton
    Left = 16
    Top = 252
    Width = 97
    Height = 17
    Caption = 'Files'
    TabOrder = 5
    OnClick = SourceClick
  end
  object rbFolders: TRadioButton
    Left = 120
    Top = 252
    Width = 97
    Height = 17
    Caption = 'Folders'
    TabOrder = 6
    OnClick = SourceClick
  end
  object edPath: TEdit
    Left = 32
    Top = 274
    Width = 385
    Height = 21
    TabOrder = 7
  end
  object btBrowse: TButton
    Left = 420
    Top = 274
    Width = 29
    Height = 21
    Caption = '...'
    TabOrder = 8
    OnClick = btBrowseClick
  end
  object cbSubfolders: TCheckBox
    Left = 32
    Top = 320
    Width = 417
    Height = 17
    Caption = 'Search in subfolders too'
    TabOrder = 9
  end
  object btOk: TButton
    Left = 16
    Top = 360
    Width = 75
    Height = 25
    Caption = 'Ok'
    Default = True
    ModalResult = 1
    TabOrder = 10
    OnClick = btOkClick
  end
  object btCancel: TButton
    Left = 96
    Top = 360
    Width = 75
    Height = 25
    Cancel = True
    Caption = 'Cancel'
    ModalResult = 2
    TabOrder = 11
  end
end
