object FormWiseModuleEdit: TFormWiseModuleEdit
  Left = 0
  Top = 0
  BorderStyle = bsDialog
  Caption = 'Wise installation project'
  ClientHeight = 350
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
  object lbProjects: TLabel
    Left = 16
    Top = 16
    Width = 100
    Height = 13
    Caption = '&Projects'
    FocusControl = lbxProjects
  end
  object lbxProjects: TListBox
    Left = 136
    Top = 16
    Width = 368
    Height = 89
    ItemHeight = 13
    TabOrder = 0
  end
  object btAdd: TButton
    Left = 136
    Top = 111
    Width = 90
    Height = 25
    Caption = '&Add...'
    TabOrder = 1
    OnClick = btAddClick
  end
  object btRemove: TButton
    Left = 232
    Top = 111
    Width = 90
    Height = 25
    Caption = '&Remove'
    TabOrder = 2
    OnClick = btRemoveClick
  end
  object lbFolder: TLabel
    Left = 16
    Top = 153
    Width = 100
    Height = 13
    Caption = '&Output folder'
    FocusControl = edFolder
  end
  object edFolder: TEdit
    Left = 136
    Top = 150
    Width = 337
    Height = 21
    TabOrder = 3
  end
  object btFolder: TButton
    Left = 479
    Top = 149
    Width = 25
    Height = 23
    Caption = '...'
    TabOrder = 4
    OnClick = btFolderClick
  end
  object lbFolderHint: TLabel
    Left = 136
    Top = 174
    Width = 368
    Height = 14
    AutoSize = False
    Caption =
      'Without it, the setups stay beside the projects'
    WordWrap = True
  end
  object lbOptions: TLabel
    Left = 16
    Top = 203
    Width = 100
    Height = 13
    Caption = 'A&dditional options'
    FocusControl = edOptions
  end
  object edOptions: TEdit
    Left = 136
    Top = 200
    Width = 368
    Height = 21
    TabOrder = 5
  end
  object lbOptionsHint: TLabel
    Left = 136
    Top = 224
    Width = 368
    Height = 14
    AutoSize = False
    Caption =
      'For example /d_VERSION_=1.0'
    WordWrap = True
  end
  object lbProgram: TLabel
    Left = 16
    Top = 253
    Width = 100
    Height = 13
    Caption = 'Pro&gram'
    FocusControl = edProgram
  end
  object edProgram: TEdit
    Left = 136
    Top = 250
    Width = 337
    Height = 21
    TabOrder = 6
  end
  object btProgram: TButton
    Left = 479
    Top = 249
    Width = 25
    Height = 23
    Caption = '...'
    TabOrder = 7
    OnClick = btProgramClick
  end
  object lbProgramHint: TLabel
    Left = 136
    Top = 274
    Width = 368
    Height = 14
    AutoSize = False
    Caption =
      'Wise32.exe. Without it, the installed version is used'
    WordWrap = True
  end
  object btOk: TButton
    Left = 16
    Top = 309
    Width = 75
    Height = 25
    Caption = 'Ok'
    Default = True
    ModalResult = 1
    TabOrder = 8
  end
  object btCancel: TButton
    Left = 97
    Top = 309
    Width = 75
    Height = 25
    Cancel = True
    Caption = 'Cancel'
    ModalResult = 2
    TabOrder = 9
  end
end
