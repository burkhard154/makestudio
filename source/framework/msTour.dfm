object FormTour: TFormTour
  Left = 0
  Top = 0
  BorderStyle = bsNone
  Caption = 'Introduction'
  ClientHeight = 560
  ClientWidth = 345
  Color = clWindow
  Font.Charset = DEFAULT_CHARSET
  Font.Color = clWindowText
  Font.Height = -11
  Font.Name = 'Tahoma'
  Font.Style = []
  OnCreate = FormCreate
  OnResize = FormResize
  PixelsPerInch = 96
  TextHeight = 13
  object lbHead: TLabel
    Left = 16
    Top = 13
    Width = 60
    Height = 13
    Caption = 'Introduction'
    Font.Charset = DEFAULT_CHARSET
    Font.Color = clGrayText
    Font.Height = -11
    Font.Name = 'Tahoma'
    Font.Style = []
    ParentFont = False
  end
  object btHide: TButton
    Left = 254
    Top = 8
    Width = 75
    Height = 25
    Anchors = [akTop, akRight]
    Caption = 'Close'
    TabOrder = 4
    OnClick = btHideClick
  end
  object sbPage: TScrollBox
    Left = 0
    Top = 40
    Width = 345
    Height = 471
    HorzScrollBar.Visible = False
    VertScrollBar.Tracking = True
    Anchors = [akLeft, akTop, akRight, akBottom]
    BorderStyle = bsNone
    TabOrder = 0
    object lbTitle: TLabel
      Left = 16
      Top = 8
      Width = 297
      Height = 13
      AutoSize = False
      ShowAccelChar = False
      WordWrap = True
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clWindowText
      Font.Height = -16
      Font.Name = 'Tahoma'
      Font.Style = [fsBold]
      ParentFont = False
    end
    object lbText: TLabel
      Left = 16
      Top = 8
      Width = 297
      Height = 13
      AutoSize = False
      ShowAccelChar = False
      WordWrap = True
    end
    object lbCode: TLabel
      Left = 16
      Top = 8
      Width = 297
      Height = 13
      AutoSize = False
      ShowAccelChar = False
      WordWrap = True
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clNavy
      Font.Height = -11
      Font.Name = 'Consolas'
      Font.Style = []
      ParentFont = False
    end
    object lbTaskHead: TLabel
      Left = 16
      Top = 8
      Width = 297
      Height = 13
      AutoSize = False
      ShowAccelChar = False
      WordWrap = True
      Caption = 'Your turn'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clWindowText
      Font.Height = -11
      Font.Name = 'Tahoma'
      Font.Style = [fsBold]
      ParentFont = False
    end
    object lbTask: TLabel
      Left = 16
      Top = 8
      Width = 297
      Height = 13
      AutoSize = False
      ShowAccelChar = False
      WordWrap = True
    end
    object lbDone: TLabel
      Left = 16
      Top = 8
      Width = 297
      Height = 13
      AutoSize = False
      ShowAccelChar = False
      WordWrap = True
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clGreen
      Font.Height = -11
      Font.Name = 'Tahoma'
      Font.Style = [fsBold]
      ParentFont = False
    end
    object btAction: TButton
      Left = 16
      Top = 200
      Width = 180
      Height = 25
      TabOrder = 0
      OnClick = btActionClick
    end
  end
  object btBack: TButton
    Left = 16
    Top = 519
    Width = 75
    Height = 25
    Anchors = [akLeft, akBottom]
    Caption = '< &Back'
    TabOrder = 1
    OnClick = btBackClick
  end
  object btNext: TButton
    Left = 96
    Top = 519
    Width = 85
    Height = 25
    Anchors = [akLeft, akBottom]
    Caption = '&Next >'
    TabOrder = 2
    OnClick = btNextClick
  end
  object btOverview: TButton
    Left = 244
    Top = 519
    Width = 85
    Height = 25
    Anchors = [akRight, akBottom]
    Caption = '&Overview'
    TabOrder = 3
    OnClick = btOverviewClick
  end
  object Timer: TTimer
    Interval = 300
    OnTimer = TimerTimer
    Left = 288
    Top = 448
  end
end
