object FormAiServiceList: TFormAiServiceList
  Left = 0
  Top = 0
  BorderStyle = bsDialog
  Caption = 'AI services'
  ClientHeight = 391
  ClientWidth = 620
  Color = clBtnFace
  Font.Charset = DEFAULT_CHARSET
  Font.Color = clWindowText
  Font.Height = -11
  Font.Name = 'Tahoma'
  Font.Style = []
  Position = poMainFormCenter
  OnCloseQuery = FormCloseQuery
  OnCreate = FormCreate
  PixelsPerInch = 96
  TextHeight = 13
  object lbList: TLabel
    Left = 16
    Top = 16
    Width = 150
    Height = 13
    Caption = 'AI &services of this computer'
    FocusControl = lvServices
  end
  object lvServices: TListView
    Left = 16
    Top = 35
    Width = 588
    Height = 180
    Columns = <
      item
        Caption = 'Name'
        Width = 130
      end
      item
        Caption = 'Address'
        Width = 210
      end
      item
        Caption = 'Model'
        Width = 145
      end
      item
        Caption = 'Key'
        Width = 78
      end>
    ColumnClick = False
    HideSelection = False
    ReadOnly = True
    RowSelect = True
    TabOrder = 0
    ViewStyle = vsReport
    OnDblClick = btChangeClick
    OnKeyDown = lvServicesKeyDown
    OnSelectItem = lvServicesSelectItem
  end
  object btAdd: TButton
    Left = 16
    Top = 227
    Width = 75
    Height = 25
    Caption = '&Add...'
    TabOrder = 1
    OnClick = btAddClick
  end
  object btChange: TButton
    Left = 96
    Top = 227
    Width = 75
    Height = 25
    Caption = '&Change...'
    TabOrder = 2
    Default = True
    OnClick = btChangeClick
  end
  object btRemove: TButton
    Left = 176
    Top = 227
    Width = 75
    Height = 25
    Caption = '&Remove'
    TabOrder = 3
    OnClick = btRemoveClick
  end
  object btDefault: TButton
    Left = 256
    Top = 227
    Width = 105
    Height = 25
    Caption = 'Use as &default'
    TabOrder = 4
    OnClick = btDefaultClick
  end
  object btTest: TButton
    Left = 366
    Top = 227
    Width = 75
    Height = 25
    Caption = '&Test'
    TabOrder = 5
    OnClick = btTestClick
  end
  object lbLimit: TLabel
    Left = 16
    Top = 270
    Width = 150
    Height = 13
    Caption = 'Re&quests in one run at most'
    FocusControl = edLimit
  end
  object edLimit: TEdit
    Left = 176
    Top = 267
    Width = 75
    Height = 21
    NumbersOnly = True
    TabOrder = 6
  end
  object lbLimitHint: TLabel
    Left = 264
    Top = 270
    Width = 300
    Height = 13
    Caption = 'Protects against a mistake in a loop'
  end
  object lbInfo: TLabel
    Left = 16
    Top = 304
    Width = 588
    Height = 34
    AutoSize = False
    Caption = 
      'Nothing is sent without a service. Programs which do not name a s' +
      'ervice use the default. The key is in the Windows Credential Mana' +
      'ger. It is only sent to the address of its service.'
    ShowAccelChar = False
    WordWrap = True
  end
  object btClose: TButton
    Left = 529
    Top = 350
    Width = 75
    Height = 25
    Caption = 'Close'
    TabOrder = 7
    Cancel = True
    ModalResult = 2
  end
end
