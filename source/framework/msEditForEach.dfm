object FormEditForEach: TFormEditForEach
  Left = 0
  Top = 0
  BorderStyle = bsDialog
  Caption = 'For each'
  ClientHeight = 561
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
  object cbOnlyNew: TCheckBox
    Left = 16
    Top = 352
    Width = 433
    Height = 17
    Caption = 'Only new entries. Those already processed are noted in this file:'
    TabOrder = 13
    OnClick = SourceClick
  end
  object edOnlyNew: TEdit
    Left = 32
    Top = 373
    Width = 290
    Height = 21
    TabOrder = 14
  end
  object btOnlyNew: TButton
    Left = 325
    Top = 373
    Width = 29
    Height = 21
    Caption = '...'
    TabOrder = 15
    OnClick = btOnlyNewClick
  end
  object btForget: TButton
    Left = 364
    Top = 371
    Width = 85
    Height = 25
    Caption = '&Forget all...'
    TabOrder = 16
    OnClick = btForgetClick
  end
  object lbKey: TLabel
    Left = 32
    Top = 404
    Width = 230
    Height = 13
    Caption = 'JSON: recognize an entry by this value'
  end
  object edKey: TEdit
    Left = 268
    Top = 401
    Width = 181
    Height = 21
    TabOrder = 17
  end
  object cbForgetMissing: TCheckBox
    Left = 32
    Top = 429
    Width = 417
    Height = 17
    Caption = 'An entry which was missing once is new when it comes back'
    TabOrder = 18
  end
  object lbMinAge: TLabel
    Left = 16
    Top = 461
    Width = 246
    Height = 13
    Caption = 'Skip files changed within the last seconds:'
  end
  object edMinAge: TEdit
    Left = 268
    Top = 458
    Width = 60
    Height = 21
    TabOrder = 19
  end
  object cbKeepGoing: TCheckBox
    Left = 16
    Top = 488
    Width = 433
    Height = 17
    Caption = 'Continue with the next entry after an error, fail at the end'
    TabOrder = 20
  end
  object btOk: TButton
    Left = 16
    Top = 520
    Width = 75
    Height = 25
    Caption = 'Ok'
    Default = True
    ModalResult = 1
    TabOrder = 21
    OnClick = btOkClick
  end
  object btCancel: TButton
    Left = 96
    Top = 520
    Width = 75
    Height = 25
    Cancel = True
    Caption = 'Cancel'
    ModalResult = 2
    TabOrder = 22
  end
end
