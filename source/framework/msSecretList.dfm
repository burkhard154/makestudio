object FormSecretList: TFormSecretList
  Left = 0
  Top = 0
  BorderStyle = bsDialog
  Caption = 'Passwords'
  ClientHeight = 337
  ClientWidth = 465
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
    Width = 87
    Height = 13
    Caption = 'Stored &passwords'
    FocusControl = lvSecrets
  end
  object lbInfo: TLabel
    Left = 16
    Top = 246
    Width = 433
    Height = 34
    AutoSize = False
    Caption = 
      'Programs read a password with the command "Secret". The passwords ar' +
      'e in the Windows Credential Manager and only belong to your user.'
    ShowAccelChar = False
    WordWrap = True
  end
  object lvSecrets: TListView
    Left = 16
    Top = 35
    Width = 433
    Height = 200
    Columns = <
      item
        Caption = 'Name'
        Width = 230
      end
      item
        Caption = 'User name'
        Width = 175
      end>
    ColumnClick = False
    HideSelection = False
    ReadOnly = True
    RowSelect = True
    TabOrder = 0
    ViewStyle = vsReport
    OnDblClick = btChangeClick
    OnKeyDown = lvSecretsKeyDown
    OnSelectItem = lvSecretsSelectItem
  end
  object btAdd: TButton
    Left = 16
    Top = 296
    Width = 75
    Height = 25
    Caption = '&Add...'
    TabOrder = 1
    OnClick = btAddClick
  end
  object btChange: TButton
    Left = 96
    Top = 296
    Width = 75
    Height = 25
    Caption = '&Change...'
    Default = True
    TabOrder = 2
    OnClick = btChangeClick
  end
  object btDelete: TButton
    Left = 176
    Top = 296
    Width = 75
    Height = 25
    Caption = '&Delete'
    TabOrder = 3
    OnClick = btDeleteClick
  end
  object btClose: TButton
    Left = 374
    Top = 296
    Width = 75
    Height = 25
    Caption = 'Close'
    Cancel = True
    ModalResult = 2
    TabOrder = 4
  end
end
