object FormEditErrorScript: TFormEditErrorScript
  Left = 0
  Top = 0
  BorderStyle = bsDialog
  Caption = 'After an error of a scheduled script'
  ClientHeight = 365
  ClientWidth = 505
  Color = clBtnFace
  Font.Charset = DEFAULT_CHARSET
  Font.Color = clWindowText
  Font.Height = -11
  Font.Name = 'Tahoma'
  Font.Style = []
  Position = poMainFormCenter
  OnCreate = FormCreate
  OnDestroy = FormDestroy
  PixelsPerInch = 96
  TextHeight = 13
  object lbInputs: TLabel
    Left = 34
    Top = 98
    Width = 36
    Height = 13
    Caption = '&Inputs'
    FocusControl = lvInputs
  end
  object lbInfo: TLabel
    Left = 16
    Top = 266
    Width = 473
    Height = 42
    AutoSize = False
    ShowAccelChar = False
    WordWrap = True
    Caption =
      'The same error is only reported once. When the script works agai' +
      'n, there is one more message. A schedule can also have a script ' +
      'of its own.'
  end
  object rbWindows: TRadioButton
    Left = 16
    Top = 16
    Width = 473
    Height = 17
    Caption = 'Show a &notification of Windows'
    TabOrder = 0
    OnClick = ControlClick
  end
  object rbScript: TRadioButton
    Left = 16
    Top = 42
    Width = 473
    Height = 17
    Caption = 'Start this &script, for example to send a mail'
    TabOrder = 1
    OnClick = ControlClick
  end
  object edFilename: TEdit
    Left = 34
    Top = 65
    Width = 343
    Height = 21
    TabOrder = 2
    OnChange = edFilenameChange
  end
  object btBrowse: TButton
    Left = 381
    Top = 65
    Width = 25
    Height = 21
    Caption = '...'
    TabOrder = 3
    OnClick = btBrowseClick
  end
  object btOpen: TButton
    Left = 414
    Top = 63
    Width = 75
    Height = 25
    Caption = 'E&dit'
    TabOrder = 4
    OnClick = btOpenClick
  end
  object lvInputs: TListView
    Left = 34
    Top = 114
    Width = 372
    Height = 81
    TabOrder = 5
    Columns = <
      item
        Caption = 'Name'
        Width = 130
      end
      item
        Caption = 'Value'
        Width = 217
      end>
    ColumnClick = False
    HideSelection = False
    ReadOnly = True
    RowSelect = True
    ViewStyle = vsReport
  end
  object btInputs: TButton
    Left = 414
    Top = 114
    Width = 75
    Height = 25
    Caption = 'C&hange...'
    TabOrder = 6
  end
  object cbRepeat: TCheckBox
    Left = 34
    Top = 209
    Width = 200
    Height = 17
    Caption = 'Report the same error a&gain after'
    TabOrder = 7
    OnClick = ControlClick
  end
  object edRepeat: TEdit
    Left = 240
    Top = 207
    Width = 49
    Height = 21
    MaxLength = 5
    NumbersOnly = True
    TabOrder = 8
  end
  object cbRepeatUnit: TComboBox
    Left = 296
    Top = 207
    Width = 81
    Height = 21
    TabOrder = 9
    Style = csDropDownList
    Items.Strings = (
      'minutes'
      'hours'
      'days')
  end
  object cbApproved: TCheckBox
    Left = 34
    Top = 235
    Width = 455
    Height = 17
    Caption = 'Only start as long as the script is not &changed'
    TabOrder = 10
  end
  object btOk: TButton
    Left = 16
    Top = 324
    Width = 75
    Height = 25
    Caption = 'Ok'
    Default = True
    ModalResult = 1
    TabOrder = 11
    OnClick = btOkClick
  end
  object btCancel: TButton
    Left = 96
    Top = 324
    Width = 75
    Height = 25
    Cancel = True
    Caption = 'Cancel'
    ModalResult = 2
    TabOrder = 12
  end
end
