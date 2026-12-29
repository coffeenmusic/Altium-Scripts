object TextForm: TTextForm
  Left = 200
  Top = 150
  BorderStyle = bsDialog
  Caption = 'Paste Mask Grid Creator - rev 1'
  ClientHeight = 418
  ClientWidth = 500
  Color = clBtnFace
  Font.Charset = DEFAULT_CHARSET
  Font.Color = clWindowText
  Font.Height = -11
  Font.Name = 'Segoe UI'
  Font.Style = []
  OldCreateOrder = False
  Position = poMainFormCenter
  PixelsPerInch = 96
  TextHeight = 13
  object lblPad: TLabel
    Left = 14
    Top = 12
    Width = 20
    Height = 13
    Caption = 'Pad'
    Font.Charset = DEFAULT_CHARSET
    Font.Color = clWindowText
    Font.Height = -11
    Font.Name = 'Segoe UI'
    Font.Style = [fsBold]
    ParentFont = False
  end
  object gbMode: TGroupBox
    Left = 12
    Top = 34
    Width = 232
    Height = 72
    Caption = ' Mode '
    TabOrder = 0
    object rbManual: TRadioButton
      Left = 12
      Top = 20
      Width = 212
      Height = 17
      Caption = 'Manual: set a minimum block size'
      Checked = True
      TabOrder = 0
      TabStop = True
      OnClick = SettingChanged
    end
    object rbAuto: TRadioButton
      Left = 12
      Top = 44
      Width = 212
      Height = 17
      Caption = 'Automatic: find the best grid'
      TabOrder = 1
      OnClick = SettingChanged
    end
  end
  object gbSettings: TGroupBox
    Left = 12
    Top = 114
    Width = 232
    Height = 140
    Caption = ' Settings '
    TabOrder = 1
    object lblMinCover: TLabel
      Left = 12
      Top = 25
      Width = 116
      Height = 13
      Caption = 'Minimum coverage (%)'
    end
    object txtMinCover: TEdit
      Left = 160
      Top = 21
      Width = 60
      Height = 21
      TabOrder = 0
      Text = '50'
      OnChange = SettingChanged
    end
    object lblMinGap: TLabel
      Left = 12
      Top = 53
      Width = 106
      Height = 13
      Caption = 'Minimum gap (mil)'
    end
    object txtMinGap: TEdit
      Left = 160
      Top = 49
      Width = 60
      Height = 21
      TabOrder = 1
      Text = '7'
      OnChange = SettingChanged
    end
    object lblMinGridSize: TLabel
      Left = 12
      Top = 81
      Width = 134
      Height = 13
      Caption = 'Minimum block size (mil)'
    end
    object txtMinGridSize: TEdit
      Left = 160
      Top = 77
      Width = 60
      Height = 21
      TabOrder = 2
      Text = '40'
      OnChange = SettingChanged
    end
    object cbEdgeGap: TCheckBox
      Left = 12
      Top = 110
      Width = 212
      Height = 17
      Caption = 'Include gap around pad edge'
      Checked = True
      State = cbChecked
      TabOrder = 3
      OnClick = SettingChanged
    end
  end
  object gbResult: TGroupBox
    Left = 12
    Top = 262
    Width = 232
    Height = 106
    Caption = ' Result '
    TabOrder = 2
    object lblBlocks: TLabel
      Left = 12
      Top = 22
      Width = 60
      Height = 13
      Caption = 'Blocks'
    end
    object lblBlocksValue: TLabel
      Left = 88
      Top = 22
      Width = 8
      Height = 13
      Caption = '-'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clWindowText
      Font.Height = -11
      Font.Name = 'Segoe UI'
      Font.Style = [fsBold]
      ParentFont = False
    end
    object lblSize: TLabel
      Left = 12
      Top = 42
      Width = 60
      Height = 13
      Caption = 'Block size'
    end
    object lblSizeValue: TLabel
      Left = 88
      Top = 42
      Width = 8
      Height = 13
      Caption = '-'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clWindowText
      Font.Height = -11
      Font.Name = 'Segoe UI'
      Font.Style = [fsBold]
      ParentFont = False
    end
    object lblGap: TLabel
      Left = 12
      Top = 62
      Width = 60
      Height = 13
      Caption = 'Gap'
    end
    object lblGapValue: TLabel
      Left = 88
      Top = 62
      Width = 8
      Height = 13
      Caption = '-'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clWindowText
      Font.Height = -11
      Font.Name = 'Segoe UI'
      Font.Style = [fsBold]
      ParentFont = False
    end
    object lblCover: TLabel
      Left = 12
      Top = 82
      Width = 60
      Height = 13
      Caption = 'Coverage'
    end
    object lblCoverValue: TLabel
      Left = 88
      Top = 82
      Width = 8
      Height = 13
      Caption = '-'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clWindowText
      Font.Height = -11
      Font.Name = 'Segoe UI'
      Font.Style = [fsBold]
      ParentFont = False
    end
  end
  object gbPreview: TGroupBox
    Left = 256
    Top = 34
    Width = 232
    Height = 334
    Caption = ' Preview '
    TabOrder = 3
    object imgPreview: TImage
      Left = 10
      Top = 20
      Width = 212
      Height = 304
    end
  end
  object lblStatus: TLabel
    Left = 14
    Top = 380
    Width = 292
    Height = 28
    AutoSize = False
    Font.Charset = DEFAULT_CHARSET
    Font.Color = clRed
    Font.Height = -11
    Font.Name = 'Segoe UI'
    Font.Style = []
    ParentFont = False
    WordWrap = True
  end
  object bRun: TButton
    Left = 314
    Top = 380
    Width = 90
    Height = 26
    Caption = 'Create Grid'
    Default = True
    TabOrder = 4
    OnClick = bRunClick
  end
  object bCancel: TButton
    Left = 410
    Top = 380
    Width = 78
    Height = 26
    Cancel = True
    Caption = 'Cancel'
    TabOrder = 5
    OnClick = bCancelClick
  end
end
