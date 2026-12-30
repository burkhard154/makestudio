object FormEditAi: TFormEditAi
  Left = 0
  Top = 0
  BorderStyle = bsDialog
  Caption = 'Ask AI'
  ClientHeight = 652
  ClientWidth = 600
  Color = clBtnFace
  Font.Charset = DEFAULT_CHARSET
  Font.Color = clWindowText
  Font.Height = -11
  Font.Name = 'Tahoma'
  Font.Style = []
  Position = poMainFormCenter
  PixelsPerInch = 96
  TextHeight = 13
  object pnTask: TPanel
    Left = 0
    Top = 0
    Width = 600
    Height = 92
    Align = alTop
    BevelOuter = bvNone
    TabOrder = 0
    object lbTask: TLabel
      Left = 16
      Top = 12
      Width = 300
      Height = 13
      Caption = '&Task, for example: Summarize this log in five sentences'
      FocusControl = mmTask
    end
    object mmTask: TMemo
      Left = 16
      Top = 28
      Width = 568
      Height = 57
      ScrollBars = ssVertical
      TabOrder = 0
    end
  end
  object pnData: TPanel
    Left = 0
    Top = 92
    Width = 600
    Height = 156
    Align = alTop
    BevelOuter = bvNone
    TabOrder = 1
    object rbNone: TRadioButton
      Left = 16
      Top = 8
      Width = 300
      Height = 17
      Caption = '&Only the task'
      TabOrder = 0
      OnClick = DataClick
    end
    object rbText: TRadioButton
      Left = 16
      Top = 28
      Width = 300
      Height = 17
      Caption = 'With this te&xt'
      TabOrder = 1
      OnClick = DataClick
    end
    object mmText: TMemo
      Left = 34
      Top = 48
      Width = 550
      Height = 57
      ScrollBars = ssVertical
      TabOrder = 2
    end
    object rbFile: TRadioButton
      Left = 16
      Top = 110
      Width = 300
      Height = 17
      Caption = 'With this &file: text, PDF or picture'
      TabOrder = 3
      OnClick = DataClick
    end
    object edFilename: TEdit
      Left = 34
      Top = 130
      Width = 521
      Height = 21
      TabOrder = 4
    end
    object btBrowse: TButton
      Left = 559
      Top = 130
      Width = 25
      Height = 21
      Caption = '...'
      TabOrder = 5
      OnClick = btBrowseClick
    end
  end
  object pnFields: TPanel
    Left = 0
    Top = 248
    Width = 600
    Height = 128
    Align = alTop
    BevelOuter = bvNone
    TabOrder = 2
    object lbFields: TLabel
      Left = 16
      Top = 8
      Width = 400
      Height = 13
      Caption = 'Fiel&ds, one per line: "kind: error | question", "urgent: yes/no", "summary: text, one sentence"'
      FocusControl = mmFields
    end
    object mmFields: TMemo
      Left = 16
      Top = 24
      Width = 568
      Height = 73
      ScrollBars = ssVertical
      TabOrder = 0
      WordWrap = False
    end
    object cbList: TCheckBox
      Left = 16
      Top = 103
      Width = 400
      Height = 17
      Caption = 'The text can contain several entries, the result is a &list'
      TabOrder = 1
    end
  end
  object pnSaveAs: TPanel
    Left = 0
    Top = 376
    Width = 600
    Height = 52
    Align = alTop
    BevelOuter = bvNone
    TabOrder = 3
    object lbSaveAs: TLabel
      Left = 16
      Top = 8
      Width = 300
      Height = 13
      Caption = 'Sa&ve the answer as (optional)'
      FocusControl = edSaveAs
    end
    object edSaveAs: TEdit
      Left = 16
      Top = 24
      Width = 539
      Height = 21
      TabOrder = 0
    end
    object btSaveAs: TButton
      Left = 559
      Top = 24
      Width = 25
      Height = 21
      Caption = '...'
      TabOrder = 1
      OnClick = btSaveAsClick
    end
  end
  object pnOptions: TPanel
    Left = 0
    Top = 428
    Width = 600
    Height = 224
    Align = alClient
    BevelOuter = bvNone
    TabOrder = 4
    object lbService: TLabel
      Left = 16
      Top = 8
      Width = 200
      Height = 13
      Caption = '&Service (empty: default)'
      FocusControl = cbService
    end
    object cbService: TComboBox
      Left = 16
      Top = 24
      Width = 176
      Height = 21
      TabOrder = 0
    end
    object lbModel: TLabel
      Left = 204
      Top = 8
      Width = 200
      Height = 13
      Caption = '&Model (empty: of the service)'
      FocusControl = edModel
    end
    object edModel: TEdit
      Left = 204
      Top = 24
      Width = 176
      Height = 21
      TabOrder = 1
    end
    object lbMaxSize: TLabel
      Left = 392
      Top = 8
      Width = 100
      Height = 13
      Caption = 'Max. &characters'
      FocusControl = edMaxSize
    end
    object edMaxSize: TEdit
      Left = 392
      Top = 24
      Width = 90
      Height = 21
      TabOrder = 2
    end
    object lbTimeout: TLabel
      Left = 494
      Top = 8
      Width = 90
      Height = 13
      Caption = 'T&imeout (s)'
      FocusControl = edTimeout
    end
    object edTimeout: TEdit
      Left = 494
      Top = 24
      Width = 90
      Height = 21
      TabOrder = 3
    end
    object lbResults: TLabel
      Left = 16
      Top = 56
      Width = 400
      Height = 13
      Caption = '&Results, one per line: TOKENS=variable or MODEL=variable'
      FocusControl = mmResults
    end
    object mmResults: TMemo
      Left = 16
      Top = 72
      Width = 568
      Height = 41
      ScrollBars = ssVertical
      TabOrder = 4
      WordWrap = False
    end
    object lbInfo: TLabel
      Left = 16
      Top = 122
      Width = 568
      Height = 52
      AutoSize = False
      Caption = 
        'The task and the data are sent to the AI service. Save the answer' +
        ' in a variable with "Save result..." in the context menu of the c' +
        'ommand. The answer can be wrong, so check it before it is used.'
      WordWrap = True
    end
    object btOk: TButton
      Left = 16
      Top = 180
      Width = 75
      Height = 25
      Caption = 'Ok'
      Default = True
      ModalResult = 1
      TabOrder = 5
      OnClick = btOkClick
    end
    object btCancel: TButton
      Left = 96
      Top = 180
      Width = 75
      Height = 25
      Cancel = True
      Caption = 'Cancel'
      ModalResult = 2
      TabOrder = 6
    end
  end
end
