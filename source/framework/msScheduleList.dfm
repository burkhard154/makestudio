object FormScheduleList: TFormScheduleList
  Left = 0
  Top = 0
  BorderStyle = bsDialog
  Caption = 'Schedule'
  ClientHeight = 439
  ClientWidth = 721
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
  object lbList: TLabel
    Left = 16
    Top = 16
    Width = 320
    Height = 13
    Caption = '&Scripts which the Windows Task Scheduler starts'
    FocusControl = lvSchedules
  end
  object lbDetails: TLabel
    Left = 16
    Top = 197
    Width = 40
    Height = 13
    Caption = '&Details'
    FocusControl = mmDetails
  end
  object lbOnError: TLabel
    Left = 16
    Top = 372
    Width = 689
    Height = 13
    AutoSize = False
    EllipsisPosition = epPathEllipsis
    ShowAccelChar = False
  end
  object lvSchedules: TListView
    Left = 16
    Top = 35
    Width = 689
    Height = 150
    TabOrder = 0
    ViewStyle = vsReport
    OnDblClick = btChangeClick
    OnKeyDown = lvSchedulesKeyDown
    OnSelectItem = lvSchedulesSelectItem
    Columns = <
      item
        Caption = 'Script'
        Width = 135
      end
      item
        Caption = 'When'
        Width = 150
      end
      item
        Caption = 'Next start'
        Width = 105
      end
      item
        Caption = 'Last start'
        Width = 105
      end
      item
        Caption = 'Result'
        Width = 170
      end>
    ColumnClick = False
    HideSelection = False
    ReadOnly = True
    RowSelect = True
  end
  object mmDetails: TMemo
    Left = 16
    Top = 216
    Width = 689
    Height = 145
    ReadOnly = True
    ScrollBars = ssVertical
    TabOrder = 1
  end
  object btAdd: TButton
    Left = 16
    Top = 398
    Width = 75
    Height = 25
    Caption = '&Add...'
    TabOrder = 2
    OnClick = btAddClick
  end
  object btChange: TButton
    Left = 96
    Top = 398
    Width = 75
    Height = 25
    Caption = '&Change...'
    Default = True
    TabOrder = 3
    OnClick = btChangeClick
  end
  object btRemove: TButton
    Left = 176
    Top = 398
    Width = 75
    Height = 25
    Caption = '&Remove'
    TabOrder = 4
    OnClick = btRemoveClick
  end
  object btStart: TButton
    Left = 272
    Top = 398
    Width = 75
    Height = 25
    Caption = 'Start &now'
    TabOrder = 5
    OnClick = btStartClick
  end
  object btLog: TButton
    Left = 352
    Top = 398
    Width = 75
    Height = 25
    Caption = 'Show &log'
    TabOrder = 6
    OnClick = btLogClick
  end
  object btOnError: TButton
    Left = 448
    Top = 398
    Width = 105
    Height = 25
    Caption = 'After an &error...'
    TabOrder = 7
    OnClick = btOnErrorClick
  end
  object btClose: TButton
    Left = 630
    Top = 398
    Width = 75
    Height = 25
    Cancel = True
    Caption = 'Close'
    ModalResult = 2
    TabOrder = 8
  end
  object tmRefresh: TTimer
    Interval = 3000
    OnTimer = tmRefreshTimer
    Left = 648
    Top = 56
  end
end
