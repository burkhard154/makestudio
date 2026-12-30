object FormExtensionList: TFormExtensionList
  Left = 0
  Top = 0
  BorderStyle = bsDialog
  Caption = 'Extensions'
  ClientHeight = 473
  ClientWidth = 640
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
  object lbSearch: TLabel
    Left = 16
    Top = 20
    Width = 33
    Height = 13
    Caption = '&Search'
    FocusControl = edSearch
  end
  object lbName: TLabel
    Left = 16
    Top = 284
    Width = 608
    Height = 13
    AutoSize = False
    Font.Charset = DEFAULT_CHARSET
    Font.Color = clWindowText
    Font.Height = -11
    Font.Name = 'Tahoma'
    Font.Style = [fsBold]
    ParentFont = False
    ShowAccelChar = False
  end
  object lbText: TLabel
    Left = 16
    Top = 301
    Width = 608
    Height = 82
    AutoSize = False
    ShowAccelChar = False
    WordWrap = True
  end
  object lbStatus: TLabel
    Left = 16
    Top = 391
    Width = 608
    Height = 30
    AutoSize = False
    ShowAccelChar = False
    WordWrap = True
  end
  object edSearch: TEdit
    Left = 72
    Top = 16
    Width = 248
    Height = 21
    TabOrder = 0
    OnChange = edSearchChange
    OnKeyDown = edSearchKeyDown
  end
  object lvExtensions: TListView
    Left = 16
    Top = 47
    Width = 608
    Height = 225
    Columns = <
      item
        Caption = 'Name'
        Width = 110
      end
      item
        Caption = 'Installed'
        Width = 70
      end
      item
        Caption = 'Available'
        Width = 70
      end
      item
        Caption = 'Description'
        Width = 330
      end>
    ColumnClick = False
    HideSelection = False
    ReadOnly = True
    RowSelect = True
    TabOrder = 1
    ViewStyle = vsReport
    OnDblClick = btInstallClick
    OnKeyDown = lvExtensionsKeyDown
    OnSelectItem = lvExtensionsSelectItem
  end
  object btInstall: TButton
    Left = 16
    Top = 432
    Width = 75
    Height = 25
    Caption = '&Install'
    Default = True
    TabOrder = 2
    OnClick = btInstallClick
  end
  object btRemove: TButton
    Left = 96
    Top = 432
    Width = 75
    Height = 25
    Caption = '&Remove'
    TabOrder = 3
    OnClick = btRemoveClick
  end
  object btUpdateAll: TButton
    Left = 176
    Top = 432
    Width = 85
    Height = 25
    Caption = 'Update &all'
    TabOrder = 4
    OnClick = btUpdateAllClick
  end
  object btHomepage: TButton
    Left = 266
    Top = 432
    Width = 75
    Height = 25
    Caption = '&Homepage'
    TabOrder = 5
    OnClick = btHomepageClick
  end
  object btCatalog: TButton
    Left = 346
    Top = 432
    Width = 75
    Height = 25
    Caption = '&Catalog...'
    TabOrder = 6
    OnClick = btCatalogClick
  end
  object btNew: TButton
    Left = 426
    Top = 432
    Width = 113
    Height = 25
    Caption = 'Ne&w extension...'
    TabOrder = 7
    OnClick = btNewClick
  end
  object btClose: TButton
    Left = 549
    Top = 432
    Width = 75
    Height = 25
    Caption = 'Close'
    Cancel = True
    ModalResult = 2
    TabOrder = 8
  end
end
