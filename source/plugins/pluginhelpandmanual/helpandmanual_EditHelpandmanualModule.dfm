object FormHelpandmanualModuleEdit: TFormHelpandmanualModuleEdit
  Left = 0
  Top = 0
  BorderStyle = bsDialog
  Caption = 'Help & Manual Project'
  ClientHeight = 276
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
  object lbFormat: TLabel
    Left = 16
    Top = 50
    Width = 100
    Height = 13
    Caption = '&Format'
    FocusControl = cbFormat
  end
  object cbFormat: TComboBox
    Left = 136
    Top = 47
    Width = 200
    Height = 21
    Style = csDropDownList
    TabOrder = 2
    OnChange = cbFormatChange
  end
  object lbOutput: TLabel
    Left = 16
    Top = 81
    Width = 100
    Height = 13
    Caption = '&Output file'
    FocusControl = edOutput
  end
  object edOutput: TEdit
    Left = 136
    Top = 78
    Width = 337
    Height = 21
    TabOrder = 3
  end
  object btOutput: TButton
    Left = 479
    Top = 77
    Width = 25
    Height = 23
    Caption = '...'
    TabOrder = 4
    OnClick = btOutputClick
  end
  object lbOutputHint: TLabel
    Left = 136
    Top = 102
    Width = 368
    Height = 14
    AutoSize = False
    Caption =
      'Without it, the project decides'
    WordWrap = True
  end
  object lbOptions: TLabel
    Left = 16
    Top = 131
    Width = 100
    Height = 13
    Caption = '&Additional options'
    FocusControl = edOptions
  end
  object edOptions: TEdit
    Left = 136
    Top = 128
    Width = 368
    Height = 21
    TabOrder = 5
  end
  object lbOptionsHint: TLabel
    Left = 136
    Top = 152
    Width = 368
    Height = 14
    AutoSize = False
    Caption =
      'For example /V="variables.txt" or /I=RELEASE'
    WordWrap = True
  end
  object lbProgram: TLabel
    Left = 16
    Top = 181
    Width = 100
    Height = 13
    Caption = 'P&rogram'
    FocusControl = edProgram
  end
  object edProgram: TEdit
    Left = 136
    Top = 178
    Width = 337
    Height = 21
    TabOrder = 6
  end
  object btProgram: TButton
    Left = 479
    Top = 177
    Width = 25
    Height = 23
    Caption = '...'
    TabOrder = 7
    OnClick = btProgramClick
  end
  object lbProgramHint: TLabel
    Left = 136
    Top = 202
    Width = 368
    Height = 14
    AutoSize = False
    Caption =
      'The newest installed version is used, if no other one is selected'
    WordWrap = True
  end
  object btOk: TButton
    Left = 16
    Top = 235
    Width = 75
    Height = 25
    Caption = 'Ok'
    Default = True
    ModalResult = 1
    TabOrder = 8
  end
  object btCancel: TButton
    Left = 97
    Top = 235
    Width = 75
    Height = 25
    Cancel = True
    Caption = 'Cancel'
    ModalResult = 2
    TabOrder = 9
  end
end
