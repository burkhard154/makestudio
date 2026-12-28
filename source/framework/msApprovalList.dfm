object FormApprovalList: TFormApprovalList
  Left = 0
  Top = 0
  BorderStyle = bsDialog
  Caption = 'AI access'
  ClientHeight = 375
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
    Width = 230
    Height = 13
    Caption = '&Scripts which AI tools can run without a question'
    FocusControl = lvScripts
  end
  object lbInfo: TLabel
    Left = 16
    Top = 272
    Width = 689
    Height = 48
    AutoSize = False
    Caption =
      'A script gets into this list with "Always allow", when an AI tool wa' +
      'nts to run it. After a change to the script, Make Studio asks again.' +
      ' As a tool it has a name of its own, for example "build_setup". AI t' +
      'ools then find it without knowing Make Studio.'
    ShowAccelChar = False
    WordWrap = True
  end
  object lvScripts: TListView
    Left = 16
    Top = 35
    Width = 689
    Height = 200
    Columns = <
      item
        Caption = 'Script'
        Width = 135
      end
      item
        Caption = 'Folder'
        Width = 220
      end
      item
        Caption = 'Allowed on'
        Width = 75
      end
      item
        Caption = 'State'
        Width = 120
      end
      item
        Caption = 'Tool'
        Width = 115
      end>
    ColumnClick = False
    HideSelection = False
    ReadOnly = True
    RowSelect = True
    TabOrder = 0
    ViewStyle = vsReport
    OnKeyDown = lvScriptsKeyDown
    OnSelectItem = lvScriptsSelectItem
  end
  object cbTool: TCheckBox
    Left = 16
    Top = 245
    Width = 400
    Height = 17
    Caption = '&Offer the selected script as a tool of its own'
    TabOrder = 1
    OnClick = cbToolClick
  end
  object btDelete: TButton
    Left = 16
    Top = 334
    Width = 75
    Height = 25
    Caption = '&Remove'
    TabOrder = 2
    OnClick = btDeleteClick
  end
  object btClose: TButton
    Left = 630
    Top = 334
    Width = 75
    Height = 25
    Cancel = True
    Caption = 'Close'
    Default = True
    ModalResult = 2
    TabOrder = 3
  end
end
