object FormAssemblyAutoPlacer: TFormAssemblyAutoPlacer
  Left = 200
  Top = 150
  BorderStyle = bsDialog
  Caption = 'Assembly Auto Placer'
  ClientHeight = 330
  ClientWidth = 340
  Color = clBtnFace
  Font.Charset = DEFAULT_CHARSET
  Font.Color = clWindowText
  Font.Height = -11
  Font.Name = 'MS Sans Serif'
  Font.Style = []
  OldCreateOrder = False
  Position = poMainFormCenter
  PixelsPerInch = 96
  TextHeight = 13
  object GroupBoxLayers: TGroupBox
    Left = 16
    Top = 12
    Width = 308
    Height = 70
    Caption = 'Assembly Layers'
    TabOrder = 0
    object CheckBoxTop: TCheckBox
      Left = 12
      Top = 20
      Width = 280
      Height = 17
      Caption = 'Top Assembly'
      Checked = True
      State = cbChecked
      TabOrder = 0
    end
    object CheckBoxBottom: TCheckBox
      Left = 12
      Top = 42
      Width = 280
      Height = 17
      Caption = 'Bottom Assembly'
      Checked = True
      State = cbChecked
      TabOrder = 1
    end
  end
  object CheckBoxSelectedOnly: TCheckBox
    Left = 16
    Top = 92
    Width = 220
    Height = 17
    Caption = 'Selected components only'
    TabOrder = 1
  end
  object LabelPadding: TLabel
    Left = 16
    Top = 122
    Width = 200
    Height = 13
    Caption = 'Padding between text and outline:'
    Font.Charset = DEFAULT_CHARSET
    Font.Color = clWindowText
    Font.Height = -11
    Font.Name = 'MS Sans Serif'
    Font.Style = [fsBold]
    ParentFont = False
  end
  object EditPadding: TEdit
    Left = 16
    Top = 140
    Width = 60
    Height = 21
    TabOrder = 2
    Text = '10'
  end
  object LabelPaddingUnits: TLabel
    Left = 84
    Top = 144
    Width = 220
    Height = 13
    Caption = '% of the outline'#39's smaller side'
  end
  object LabelMaxHeight: TLabel
    Left = 16
    Top = 174
    Width = 220
    Height = 13
    Caption = 'Maximum text height (0 = no limit):'
    Font.Charset = DEFAULT_CHARSET
    Font.Color = clWindowText
    Font.Height = -11
    Font.Name = 'MS Sans Serif'
    Font.Style = [fsBold]
    ParentFont = False
  end
  object EditMaxHeight: TEdit
    Left = 16
    Top = 192
    Width = 60
    Height = 21
    TabOrder = 3
    Text = '0'
  end
  object LabelUnits: TLabel
    Left = 84
    Top = 196
    Width = 40
    Height = 13
    Caption = 'mils'
  end
  object Bevel1: TBevel
    Left = 8
    Top = 226
    Width = 324
    Height = 2
  end
  object ButtonApply: TButton
    Left = 16
    Top = 238
    Width = 90
    Height = 30
    Caption = 'Apply'
    Default = True
    TabOrder = 4
    OnClick = ButtonApplyClick
  end
  object ButtonClose: TButton
    Left = 120
    Top = 238
    Width = 90
    Height = 30
    Caption = 'Close'
    TabOrder = 5
    OnClick = ButtonCloseClick
  end
  object LabelStatus: TLabel
    Left = 16
    Top = 280
    Width = 308
    Height = 40
    AutoSize = False
    WordWrap = True
  end
end
