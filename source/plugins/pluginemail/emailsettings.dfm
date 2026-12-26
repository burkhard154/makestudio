object FormEmailSettings: TFormEmailSettings
  Left = 300
  Top = 113
  BorderStyle = bsDialog
  Caption = 'Email settings'
  ClientHeight = 323
  ClientWidth = 465
  Color = clBtnFace
  Font.Charset = DEFAULT_CHARSET
  Font.Color = clWindowText
  Font.Height = -11
  Font.Name = 'Tahoma'
  Font.Style = []
  Position = poScreenCenter
  PixelsPerInch = 96
  TextHeight = 13
  object cxLabel2: TLabel
    Left = 16
    Top = 19
    Width = 70
    Height = 13
    Caption = '&Mail server'
    FocusControl = edMailserver
  end
  object cxLabel4: TLabel
    Left = 16
    Top = 50
    Width = 70
    Height = 13
    Caption = '&User name'
    FocusControl = edMailuser
  end
  object cxLabel3: TLabel
    Left = 16
    Top = 81
    Width = 70
    Height = 13
    Caption = '&Password'
    FocusControl = edMailpassword
  end
  object cxLabel5: TLabel
    Left = 16
    Top = 112
    Width = 70
    Height = 13
    Caption = '&Encryption'
    FocusControl = cbMailSSL
  end
  object cxLabel6: TLabel
    Left = 16
    Top = 143
    Width = 70
    Height = 13
    Caption = 'P&ort'
    FocusControl = edMailSSLPort
  end
  object cxLabel7: TLabel
    Left = 16
    Top = 174
    Width = 70
    Height = 13
    Caption = 'Sender &name'
    FocusControl = edMailSenderName
  end
  object cxLabel8: TLabel
    Left = 16
    Top = 205
    Width = 70
    Height = 13
    Caption = 'Sender &address'
    FocusControl = edMailsenderaddress
  end
  object Label1: TLabel
    Left = 16
    Top = 240
    Width = 433
    Height = 26
    AutoSize = False
    Caption = 
      'Used by all "Send email" commands. Windows stores the password e' +
      'ncrypted for your user.'
    WordWrap = True
  end
  object lbPasswordHint: TLabel
    Left = 344
    Top = 81
    Width = 106
    Height = 26
    AutoSize = False
    Caption = 'Not stored yet'
    WordWrap = True
  end
  object edMailserver: TEdit
    Left = 120
    Top = 16
    Width = 313
    Height = 21
    TabOrder = 0
  end
  object edMailuser: TEdit
    Left = 120
    Top = 47
    Width = 313
    Height = 21
    TabOrder = 1
    OnChange = edMailuserChange
  end
  object edMailpassword: TEdit
    Left = 120
    Top = 78
    Width = 209
    Height = 21
    PasswordChar = '*'
    TabOrder = 2
  end
  object cbMailSSL: TComboBox
    Left = 120
    Top = 109
    Width = 209
    Height = 21
    Style = csDropDownList
    TabOrder = 3
    Items.Strings = (
      'None'
      'TLS (STARTTLS)')
  end
  object edMailSSLPort: TEdit
    Left = 120
    Top = 140
    Width = 73
    Height = 21
    TabOrder = 4
  end
  object edMailSenderName: TEdit
    Left = 120
    Top = 171
    Width = 313
    Height = 21
    TabOrder = 5
  end
  object edMailsenderaddress: TEdit
    Left = 120
    Top = 202
    Width = 313
    Height = 21
    TabOrder = 6
  end
  object btOk: TButton
    Left = 16
    Top = 282
    Width = 75
    Height = 25
    Caption = 'Ok'
    Default = True
    ModalResult = 1
    TabOrder = 7
    OnClick = btOkClick
  end
  object btCancel: TButton
    Left = 96
    Top = 282
    Width = 75
    Height = 25
    Cancel = True
    Caption = 'Cancel'
    ModalResult = 2
    TabOrder = 8
  end
end
