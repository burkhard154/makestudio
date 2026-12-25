object FormAskInputs: TFormAskInputs
  Left = 0
  Top = 0
  BorderStyle = bsDialog
  Caption = 'Inputs of the program'
  ClientHeight = 201
  ClientWidth = 505
  Color = clBtnFace
  Font.Charset = DEFAULT_CHARSET
  Font.Color = clWindowText
  Font.Height = -11
  Font.Name = 'Tahoma'
  Font.Style = []
  DefaultMonitor = dmDesktop
  PixelsPerInch = 96
  TextHeight = 13
  object sbInputs: TScrollBox
    Left = 0
    Top = 0
    Width = 505
    Height = 152
    HorzScrollBar.Visible = False
    VertScrollBar.Tracking = True
    Align = alClient
    AutoScroll = False
    BorderStyle = bsNone
    TabOrder = 0
  end
  object pnButtons: TPanel
    Left = 0
    Top = 152
    Width = 505
    Height = 49
    Align = alBottom
    BevelOuter = bvNone
    TabOrder = 1
    object btStart: TButton
      Left = 16
      Top = 8
      Width = 75
      Height = 25
      Caption = 'Start'
      Default = True
      ModalResult = 1
      TabOrder = 0
      OnClick = btStartClick
    end
    object btCancel: TButton
      Left = 96
      Top = 8
      Width = 75
      Height = 25
      Cancel = True
      Caption = 'Cancel'
      ModalResult = 2
      TabOrder = 1
    end
    object btDefaults: TButton
      Left = 192
      Top = 8
      Width = 105
      Height = 25
      Caption = '&Default values'
      TabOrder = 2
      OnClick = btDefaultsClick
    end
  end
end
