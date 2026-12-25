object FormEditRun: TFormEditRun
  Left = 0
  Top = 0
  BorderStyle = bsDialog
  Caption = 'Run script'
  ClientHeight = 393
  ClientWidth = 505
  Color = clBtnFace
  Font.Charset = DEFAULT_CHARSET
  Font.Color = clWindowText
  Font.Height = -11
  Font.Name = 'Tahoma'
  Font.Style = []
  Position = poMainFormCenter
  PixelsPerInch = 96
  TextHeight = 13
  object lbFilename: TLabel
    Left = 16
    Top = 16
    Width = 27
    Height = 13
    Caption = '&Script'
    FocusControl = edFilename
  end
  object lbInputs: TLabel
    Left = 16
    Top = 68
    Width = 300
    Height = 13
    Caption = 'I&nputs, one per line: NAME=value'
    FocusControl = mmInputs
  end
  object lbResults: TLabel
    Left = 16
    Top = 204
    Width = 300
    Height = 13
    Caption = '&Results, one per line: NAME=variable of this program'
    FocusControl = mmResults
  end
  object edFilename: TEdit
    Left = 16
    Top = 32
    Width = 361
    Height = 21
    TabOrder = 0
  end
  object btBrowse: TButton
    Left = 381
    Top = 32
    Width = 25
    Height = 21
    Caption = '...'
    TabOrder = 1
    OnClick = btBrowseClick
  end
  object btOpen: TButton
    Left = 414
    Top = 30
    Width = 75
    Height = 25
    Caption = '&Edit'
    TabOrder = 2
    OnClick = btOpenClick
  end
  object mmInputs: TMemo
    Left = 16
    Top = 84
    Width = 473
    Height = 105
    ScrollBars = ssBoth
    TabOrder = 3
    WordWrap = False
  end
  object mmResults: TMemo
    Left = 16
    Top = 220
    Width = 473
    Height = 65
    ScrollBars = ssBoth
    TabOrder = 4
    WordWrap = False
  end
  object btInsert: TButton
    Left = 16
    Top = 296
    Width = 185
    Height = 25
    Caption = '&Insert input or result...'
    TabOrder = 5
    OnClick = btInsertClick
  end
  object btOk: TButton
    Left = 16
    Top = 352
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
    Top = 352
    Width = 75
    Height = 25
    Cancel = True
    Caption = 'Cancel'
    ModalResult = 2
    TabOrder = 7
  end
  object pmInsert: TPopupMenu
    Left = 440
    Top = 296
  end
end
