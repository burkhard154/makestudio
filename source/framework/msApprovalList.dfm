object FormApprovalList: TFormApprovalList
  Left = 0
  Top = 0
  BorderStyle = bsDialog
  Caption = 'AI access'
  ClientHeight = 337
  ClientWidth = 625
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
    Top = 246
    Width = 593
    Height = 34
    AutoSize = False
    Caption =
      'A script gets into this list with "Always allow", when an AI tool wa' +
      'nts to run it. After a change to the script, Make Studio asks again.'
    ShowAccelChar = False
    WordWrap = True
  end
  object lvScripts: TListView
    Left = 16
    Top = 35
    Width = 593
    Height = 200
    Columns = <
      item
        Caption = 'Script'
        Width = 130
      end
      item
        Caption = 'Folder'
        Width = 240
      end
      item
        Caption = 'Allowed on'
        Width = 75
      end
      item
        Caption = 'State'
        Width = 120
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
  object btDelete: TButton
    Left = 16
    Top = 296
    Width = 75
    Height = 25
    Caption = '&Remove'
    TabOrder = 1
    OnClick = btDeleteClick
  end
  object btClose: TButton
    Left = 534
    Top = 296
    Width = 75
    Height = 25
    Cancel = True
    Caption = 'Close'
    Default = True
    ModalResult = 2
    TabOrder = 2
  end
end
