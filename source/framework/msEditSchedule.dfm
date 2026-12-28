object FormEditSchedule: TFormEditSchedule
  Left = 0
  Top = 0
  BorderStyle = bsDialog
  Caption = 'Schedule'
  ClientHeight = 585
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
  object pnTime: TPanel
    Left = 0
    Top = 0
    Width = 505
    Height = 200
    Align = alTop
    BevelOuter = bvNone
    TabOrder = 0
    object lbFilename: TLabel
      Left = 16
      Top = 16
      Width = 27
      Height = 13
      Caption = '&Script'
      FocusControl = edFilename
    end
    object lbStart: TLabel
      Left = 16
      Top = 68
      Width = 28
      Height = 13
      Caption = 'Start'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clWindowText
      Font.Height = -11
      Font.Name = 'Tahoma'
      Font.Style = [fsBold]
      ParentFont = False
    end
    object edFilename: TEdit
      Left = 16
      Top = 32
      Width = 361
      Height = 21
      TabOrder = 0
      OnChange = edFilenameChange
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
      Caption = 'E&dit'
      TabOrder = 2
      OnClick = btOpenClick
    end
    object rbEvery: TRadioButton
      Left = 16
      Top = 90
      Width = 75
      Height = 17
      Caption = 'E&very'
      TabOrder = 3
      OnClick = ControlClick
    end
    object edEvery: TEdit
      Left = 96
      Top = 88
      Width = 49
      Height = 21
      MaxLength = 5
      NumbersOnly = True
      TabOrder = 4
    end
    object cbEvery: TComboBox
      Left = 152
      Top = 88
      Width = 81
      Height = 21
      TabOrder = 5
      OnChange = ControlClick
      Style = csDropDownList
      Items.Strings = (
        'minutes'
        'hours'
        'days')
    end
    object rbDays: TRadioButton
      Left = 16
      Top = 119
      Width = 75
      Height = 17
      Caption = '&On'
      TabOrder = 6
      OnClick = ControlClick
    end
    object cbDay1: TCheckBox
      Left = 96
      Top = 119
      Width = 52
      Height = 17
      Caption = 'Mon'
      TabOrder = 7
    end
    object cbDay2: TCheckBox
      Left = 152
      Top = 119
      Width = 52
      Height = 17
      Caption = 'Tue'
      TabOrder = 8
    end
    object cbDay3: TCheckBox
      Left = 208
      Top = 119
      Width = 52
      Height = 17
      Caption = 'Wed'
      TabOrder = 9
    end
    object cbDay4: TCheckBox
      Left = 264
      Top = 119
      Width = 52
      Height = 17
      Caption = 'Thu'
      TabOrder = 10
    end
    object cbDay5: TCheckBox
      Left = 320
      Top = 119
      Width = 52
      Height = 17
      Caption = 'Fri'
      TabOrder = 11
    end
    object cbDay6: TCheckBox
      Left = 376
      Top = 119
      Width = 52
      Height = 17
      Caption = 'Sat'
      TabOrder = 12
    end
    object cbDay7: TCheckBox
      Left = 432
      Top = 119
      Width = 52
      Height = 17
      Caption = 'Sun'
      TabOrder = 13
    end
    object cbAt: TCheckBox
      Left = 96
      Top = 148
      Width = 49
      Height = 17
      Caption = 'a&t'
      TabOrder = 14
      OnClick = ControlClick
    end
    object dtAt: TDateTimePicker
      Left = 152
      Top = 146
      Width = 81
      Height = 21
      Date = 46000.000000000000000000
      Format = 'HH:mm'
      Time = 0.250000000000000000
      Kind = dtkTime
      TabOrder = 15
    end
    object rbOther: TRadioButton
      Left = 16
      Top = 175
      Width = 400
      Height = 17
      Caption = 'As set in the Task Scheduler of &Windows'
      TabOrder = 16
      OnClick = ControlClick
    end
  end
  object pnRest: TPanel
    Left = 0
    Top = 200
    Width = 505
    Height = 385
    Align = alClient
    BevelOuter = bvNone
    TabOrder = 1
    object lbInputs: TLabel
      Left = 16
      Top = 16
      Width = 36
      Height = 13
      Caption = '&Inputs'
      FocusControl = lvInputs
    end
    object lbError: TLabel
      Left = 16
      Top = 126
      Width = 80
      Height = 13
      Caption = 'After an error'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clWindowText
      Font.Height = -11
      Font.Name = 'Tahoma'
      Font.Style = [fsBold]
      ParentFont = False
    end
    object lbOptions: TLabel
      Left = 16
      Top = 234
      Width = 44
      Height = 13
      Caption = 'Options'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clWindowText
      Font.Height = -11
      Font.Name = 'Tahoma'
      Font.Style = [fsBold]
      ParentFont = False
    end
    object lbLimit: TLabel
      Left = 16
      Top = 256
      Width = 130
      Height = 13
      Caption = 'End the script a&fter'
      FocusControl = edLimit
    end
    object lvInputs: TListView
      Left = 16
      Top = 32
      Width = 390
      Height = 81
      TabOrder = 0
      Columns = <
        item
          Caption = 'Name'
          Width = 130
        end
        item
          Caption = 'Value'
          Width = 235
        end>
      ColumnClick = False
      HideSelection = False
      ReadOnly = True
      RowSelect = True
      ViewStyle = vsReport
    end
    object btInputs: TButton
      Left = 414
      Top = 32
      Width = 75
      Height = 25
      Caption = 'C&hange...'
      TabOrder = 1
    end
    object rbCommon: TRadioButton
      Left = 16
      Top = 146
      Width = 400
      Height = 17
      Caption = '&As set for all schedules'
      TabOrder = 2
      OnClick = ControlClick
    end
    object rbOwn: TRadioButton
      Left = 16
      Top = 172
      Width = 130
      Height = 17
      Caption = 'Start this scri&pt'
      TabOrder = 3
      OnClick = ControlClick
    end
    object edErrorScript: TEdit
      Left = 152
      Top = 170
      Width = 308
      Height = 21
      TabOrder = 4
    end
    object btErrorScript: TButton
      Left = 464
      Top = 170
      Width = 25
      Height = 21
      Caption = '...'
      TabOrder = 5
      OnClick = btErrorScriptClick
    end
    object cbRepeat: TCheckBox
      Left = 152
      Top = 199
      Width = 190
      Height = 17
      Caption = 'Report the same error a&gain after'
      TabOrder = 6
      OnClick = ControlClick
    end
    object edRepeat: TEdit
      Left = 351
      Top = 197
      Width = 49
      Height = 21
      MaxLength = 5
      NumbersOnly = True
      TabOrder = 7
    end
    object cbRepeatUnit: TComboBox
      Left = 408
      Top = 197
      Width = 81
      Height = 21
      TabOrder = 8
      Style = csDropDownList
      Items.Strings = (
        'minutes'
        'hours'
        'days')
    end
    object edLimit: TEdit
      Left = 152
      Top = 253
      Width = 49
      Height = 21
      MaxLength = 5
      NumbersOnly = True
      TabOrder = 9
    end
    object cbLimit: TComboBox
      Left = 208
      Top = 253
      Width = 81
      Height = 21
      TabOrder = 10
      Style = csDropDownList
      Items.Strings = (
        'minutes'
        'hours'
        'days')
    end
    object cbApproved: TCheckBox
      Left = 16
      Top = 283
      Width = 473
      Height = 17
      Caption = 'Only start as long as the script is not &changed'
      TabOrder = 11
    end
    object cbActive: TCheckBox
      Left = 16
      Top = 307
      Width = 473
      Height = 17
      Caption = 'Schedu&le is active'
      TabOrder = 12
    end
    object btOk: TButton
      Left = 16
      Top = 344
      Width = 75
      Height = 25
      Caption = 'Ok'
      Default = True
      ModalResult = 1
      TabOrder = 13
      OnClick = btOkClick
    end
    object btCancel: TButton
      Left = 96
      Top = 344
      Width = 75
      Height = 25
      Cancel = True
      Caption = 'Cancel'
      ModalResult = 2
      TabOrder = 14
    end
  end
end
