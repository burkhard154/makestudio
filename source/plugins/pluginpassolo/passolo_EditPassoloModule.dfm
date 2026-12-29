object FormPassoloModuleEdit: TFormPassoloModuleEdit
  Left = 0
  Top = 0
  BorderStyle = bsDialog
  Caption = 'Passolo Project'
  ClientHeight = 204
  ClientWidth = 520
  Color = clBtnFace
  Font.Charset = DEFAULT_CHARSET
  Font.Color = clWindowText
  Font.Height = -11
  Font.Name = 'Tahoma'
  Font.Style = []
  Position = poMainFormCenter
  PixelsPerInch = 96
  TextHeight = 13
  object lbProject: TLabel
    Left = 16
    Top = 19
    Width = 100
    Height = 13
    Caption = '&Project'
    FocusControl = edProject
  end
  object edProject: TEdit
    Left = 136
    Top = 16
    Width = 337
    Height = 21
    TabOrder = 0
  end
  object btProject: TButton
    Left = 479
    Top = 15
    Width = 25
    Height = 23
    Caption = '...'
    TabOrder = 1
    OnClick = btProjectClick
  end
  object lbCommands: TLabel
    Left = 16
    Top = 50
    Width = 100
    Height = 13
    Caption = 'Co&mmands'
    FocusControl = edCommands
  end
  object edCommands: TEdit
    Left = 136
    Top = 47
    Width = 368
    Height = 21
    TabOrder = 2
  end
  object lbCommandsHint: TLabel
    Left = 136
    Top = 71
    Width = 368
    Height = 28
    AutoSize = False
    Caption =
      'For example /update /generate lang:German. Without commands, all string ' +
      'lists are updated and all translated files are created'
    WordWrap = True
  end
  object lbProgram: TLabel
    Left = 16
    Top = 112
    Width = 100
    Height = 13
    Caption = 'P&rogram'
    FocusControl = edProgram
  end
  object edProgram: TEdit
    Left = 136
    Top = 109
    Width = 337
    Height = 21
    TabOrder = 3
  end
  object btProgram: TButton
    Left = 479
    Top = 108
    Width = 25
    Height = 23
    Caption = '...'
    TabOrder = 4
    OnClick = btProgramClick
  end
  object lbProgramHint: TLabel
    Left = 136
    Top = 133
    Width = 368
    Height = 14
    AutoSize = False
    Caption =
      'The newest installed version is used, if no other one is selected'
    WordWrap = True
  end
  object btOk: TButton
    Left = 16
    Top = 163
    Width = 75
    Height = 25
    Caption = 'Ok'
    Default = True
    ModalResult = 1
    TabOrder = 5
  end
  object btCancel: TButton
    Left = 97
    Top = 163
    Width = 75
    Height = 25
    Cancel = True
    Caption = 'Cancel'
    ModalResult = 2
    TabOrder = 6
  end
end
