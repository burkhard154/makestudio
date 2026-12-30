object FormEditExternal: TFormEditExternal
  Left = 0
  Top = 0
  BorderIcons = [biSystemMenu, biMaximize]
  Caption = 'Program'
  ClientHeight = 666
  ClientWidth = 633
  Color = clBtnFace
  Constraints.MinHeight = 300
  Constraints.MinWidth = 520
  Font.Charset = DEFAULT_CHARSET
  Font.Color = clWindowText
  Font.Height = -11
  Font.Name = 'Tahoma'
  Font.Style = []
  Position = poMainFormCenter
  PixelsPerInch = 96
  TextHeight = 13
  object pnFile: TPanel
    Left = 0
    Top = 0
    Width = 633
    Height = 52
    Align = alTop
    BevelOuter = bvNone
    TabOrder = 0
    object lbFilename: TLabel
      Left = 16
      Top = 8
      Width = 300
      Height = 13
      Caption = '&File'
      FocusControl = edFilename
    end
    object edFilename: TEdit
      Left = 16
      Top = 24
      Width = 572
      Height = 21
      Anchors = [akLeft, akTop, akRight]
      TabOrder = 0
    end
    object btBrowse: TButton
      Left = 592
      Top = 24
      Width = 25
      Height = 21
      Anchors = [akTop, akRight]
      Caption = '...'
      TabOrder = 1
      OnClick = btBrowseClick
    end
  end
  object pnCode: TPanel
    Left = 0
    Top = 52
    Width = 633
    Height = 208
    Align = alClient
    BevelOuter = bvNone
    TabOrder = 1
    object lbCode: TLabel
      Left = 16
      Top = 8
      Width = 300
      Height = 13
      Caption = '&Code'
      FocusControl = edCode
    end
    object edCode: TSynEdit
      Left = 16
      Top = 24
      Width = 601
      Height = 178
      Anchors = [akLeft, akTop, akRight, akBottom]
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clWindowText
      Font.Height = -13
      Font.Name = 'Consolas'
      Font.Style = []
      ParentFont = False
      TabOrder = 0
      Gutter.ShowLineNumbers = True
      Gutter.Bands = <
        item
          Kind = gbkLineNumbers
        end
        item
          Kind = gbkMargin
          Width = 3
        end>
      RightEdge = 0
      TabWidth = 4
    end
  end
  object pnArguments: TPanel
    Left = 0
    Top = 260
    Width = 633
    Height = 100
    Align = alBottom
    BevelOuter = bvNone
    TabOrder = 2
    object lbArguments: TLabel
      Left = 16
      Top = 8
      Width = 300
      Height = 13
      Caption = '&Arguments, one per line'
      FocusControl = mmArguments
    end
    object mmArguments: TMemo
      Left = 16
      Top = 24
      Width = 601
      Height = 69
      Anchors = [akLeft, akTop, akRight]
      ScrollBars = ssBoth
      TabOrder = 0
      WordWrap = False
    end
  end
  object pnInputs: TPanel
    Left = 0
    Top = 348
    Width = 633
    Height = 100
    Align = alBottom
    BevelOuter = bvNone
    TabOrder = 3
    object lbInputs: TLabel
      Left = 16
      Top = 8
      Width = 300
      Height = 13
      Caption = 'I&nputs, one per line: NAME=value. The program gets them as environment variables MS_NAME'
      FocusControl = mmInputs
    end
    object mmInputs: TMemo
      Left = 16
      Top = 24
      Width = 601
      Height = 69
      Anchors = [akLeft, akTop, akRight]
      ScrollBars = ssBoth
      TabOrder = 0
      WordWrap = False
    end
  end
  object pnResults: TPanel
    Left = 0
    Top = 448
    Width = 633
    Height = 100
    Align = alBottom
    BevelOuter = bvNone
    TabOrder = 4
    object lbResults: TLabel
      Left = 16
      Top = 8
      Width = 300
      Height = 13
      Caption = '&Results, one per line: NAME=variable. The program writes them as JSON to the file in MS_RESULTS'
      FocusControl = mmResults
    end
    object mmResults: TMemo
      Left = 16
      Top = 24
      Width = 601
      Height = 69
      Anchors = [akLeft, akTop, akRight]
      ScrollBars = ssBoth
      TabOrder = 0
      WordWrap = False
    end
  end
  object pnVersion: TPanel
    Left = 0
    Top = 536
    Width = 633
    Height = 52
    Align = alBottom
    BevelOuter = bvNone
    TabOrder = 5
    object lbVersion: TLabel
      Left = 16
      Top = 8
      Width = 300
      Height = 13
      Caption = '&Version'
      FocusControl = edVersion
    end
    object edVersion: TEdit
      Left = 16
      Top = 24
      Width = 185
      Height = 21
      TabOrder = 0
    end
    object cbVersion: TComboBox
      Left = 16
      Top = 24
      Width = 185
      Height = 21
      Style = csDropDownList
      TabOrder = 1
      Items.Strings = (
        '5.1 (part of Windows)'
        '7')
    end
  end
  object pnMessages: TPanel
    Left = 0
    Top = 588
    Width = 633
    Height = 29
    Align = alBottom
    BevelOuter = bvNone
    TabOrder = 6
    object cbFindMessages: TCheckBox
      Left = 16
      Top = 8
      Width = 601
      Height = 17
      Anchors = [akLeft, akTop, akRight]
      Caption = 'Find &errors and warnings in the output'
      TabOrder = 0
    end
  end
  object pnButtons: TPanel
    Left = 0
    Top = 617
    Width = 633
    Height = 49
    Align = alBottom
    BevelOuter = bvNone
    TabOrder = 7
    object btOk: TButton
      Left = 16
      Top = 12
      Width = 75
      Height = 25
      Caption = 'Ok'
      Default = True
      ModalResult = 1
      TabOrder = 0
      OnClick = btOkClick
    end
    object btCancel: TButton
      Left = 96
      Top = 12
      Width = 75
      Height = 25
      Cancel = True
      Caption = 'Cancel'
      ModalResult = 2
      TabOrder = 1
    end
  end
end
