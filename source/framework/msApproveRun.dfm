object FormApproveRun: TFormApproveRun
  Left = 0
  Top = 0
  ActiveControl = btNo
  BorderIcons = [biSystemMenu, biMaximize]
  Caption = 'Make Studio'
  ClientHeight = 573
  ClientWidth = 656
  Color = clBtnFace
  Constraints.MinHeight = 480
  Constraints.MinWidth = 520
  Font.Charset = DEFAULT_CHARSET
  Font.Color = clWindowText
  Font.Height = -11
  Font.Name = 'Tahoma'
  Font.Style = []
  FormStyle = fsStayOnTop
  Position = poScreenCenter
  OnShow = FormShow
  PixelsPerInch = 96
  TextHeight = 13
  object lbTitle: TLabel
    Left = 16
    Top = 16
    Width = 624
    Height = 13
    Caption = 'An AI tool wants to run this script. Do you allow it?'
    Font.Charset = DEFAULT_CHARSET
    Font.Color = clWindowText
    Font.Height = -11
    Font.Name = 'Tahoma'
    Font.Style = [fsBold]
    ParentFont = False
  end
  object lbPath: TLabel
    Left = 16
    Top = 44
    Width = 29
    Height = 13
    Caption = '&Script'
    FocusControl = edPath
  end
  object lbValues: TLabel
    Left = 16
    Top = 72
    Width = 97
    Height = 13
    Caption = '&Details'
    FocusControl = mmValues
  end
  object lbFile: TLabel
    Left = 16
    Top = 188
    Width = 97
    Height = 13
    Caption = '&Files'
    FocusControl = cbFile
  end
  object lbInfo: TLabel
    Left = 16
    Top = 486
    Width = 624
    Height = 30
    Anchors = [akLeft, akRight, akBottom]
    AutoSize = False
    ShowAccelChar = False
    WordWrap = True
  end
  object edPath: TEdit
    Left = 80
    Top = 40
    Width = 560
    Height = 21
    Anchors = [akLeft, akTop, akRight]
    ParentColor = True
    ReadOnly = True
    TabOrder = 0
  end
  object mmValues: TMemo
    Left = 80
    Top = 69
    Width = 560
    Height = 107
    Anchors = [akLeft, akTop, akRight]
    ReadOnly = True
    ScrollBars = ssVertical
    TabOrder = 1
  end
  object cbFile: TComboBox
    Left = 80
    Top = 184
    Width = 560
    Height = 21
    Style = csDropDownList
    Anchors = [akLeft, akTop, akRight]
    TabOrder = 2
    OnChange = cbFileChange
  end
  object mmText: TMemo
    Left = 16
    Top = 213
    Width = 624
    Height = 265
    Anchors = [akLeft, akTop, akRight, akBottom]
    Font.Charset = DEFAULT_CHARSET
    Font.Color = clWindowText
    Font.Height = -12
    Font.Name = 'Consolas'
    Font.Style = []
    ParentFont = False
    ReadOnly = True
    ScrollBars = ssVertical
    TabOrder = 3
  end
  object btOnce: TButton
    Left = 288
    Top = 532
    Width = 100
    Height = 25
    Anchors = [akRight, akBottom]
    Caption = '&Run once'
    Enabled = False
    TabOrder = 5
    OnClick = btOnceClick
  end
  object btAlways: TButton
    Left = 396
    Top = 532
    Width = 120
    Height = 25
    Anchors = [akRight, akBottom]
    Caption = '&Always allow'
    Enabled = False
    TabOrder = 6
    OnClick = btAlwaysClick
  end
  object btNo: TButton
    Left = 524
    Top = 532
    Width = 116
    Height = 25
    Anchors = [akRight, akBottom]
    Cancel = True
    Caption = 'Do not run'
    Default = True
    TabOrder = 4
    OnClick = btNoClick
  end
  object tmState: TTimer
    Interval = 200
    OnTimer = tmStateTimer
    Left = 24
    Top = 520
  end
end
