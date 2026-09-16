object FormPolygonCorners: TFormPolygonCorners
  Left = 200
  Top = 150
  BorderStyle = bsDialog
  Caption = 'Polygon Corner Style'
  ClientHeight = 300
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
  object GroupBoxStyle: TGroupBox
    Left = 16
    Top = 12
    Width = 308
    Height = 70
    Caption = 'Corner Style'
    TabOrder = 0
    object RadioButtonArc: TRadioButton
      Left = 12
      Top = 20
      Width = 280
      Height = 17
      Caption = 'Arc (rounded corner)'
      Checked = True
      TabOrder = 0
    end
    object RadioButtonChamfer: TRadioButton
      Left = 12
      Top = 42
      Width = 280
      Height = 17
      Caption = 'Chamfer (straight cut across the corner)'
      TabOrder = 1
    end
  end
  object LabelSize: TLabel
    Left = 16
    Top = 96
    Width = 220
    Height = 13
    Caption = 'Size (arc radius / chamfer setback per edge):'
    Font.Charset = DEFAULT_CHARSET
    Font.Color = clWindowText
    Font.Height = -11
    Font.Name = 'MS Sans Serif'
    Font.Style = [fsBold]
    ParentFont = False
  end
  object EditSize: TEdit
    Left = 16
    Top = 114
    Width = 100
    Height = 21
    TabOrder = 1
    Text = '20'
  end
  object LabelUnits: TLabel
    Left = 124
    Top = 118
    Width = 40
    Height = 13
    Caption = 'mils'
  end
  object LabelLayer: TLabel
    Left = 16
    Top = 148
    Width = 40
    Height = 13
    Caption = 'Layer:'
    Font.Charset = DEFAULT_CHARSET
    Font.Color = clWindowText
    Font.Height = -11
    Font.Name = 'MS Sans Serif'
    Font.Style = [fsBold]
    ParentFont = False
  end
  object ComboBoxLayer: TComboBox
    Left = 16
    Top = 166
    Width = 308
    Height = 21
    Style = csDropDownList
    TabOrder = 2
  end
  object CheckBoxSelectedOnly: TCheckBox
    Left = 16
    Top = 198
    Width = 220
    Height = 17
    Caption = 'Selected polygons only'
    TabOrder = 3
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
    Top = 278
    Width = 3
    Height = 13
  end
end
