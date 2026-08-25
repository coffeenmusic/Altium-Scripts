object FormRotateDesignators: TFormRotateDesignators
  Left = 200
  Top = 150
  BorderStyle = bsDialog
  Caption = 'Rotate Designators'
  ClientHeight = 320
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
  object LabelRotation: TLabel
    Left = 16
    Top = 20
    Width = 140
    Height = 13
    Caption = 'Rotation Amount (degrees):'
    Font.Charset = DEFAULT_CHARSET
    Font.Color = clWindowText
    Font.Height = -11
    Font.Name = 'MS Sans Serif'
    Font.Style = [fsBold]
    ParentFont = False
  end
  object LabelLayers: TLabel
    Left = 16
    Top = 52
    Width = 180
    Height = 13
    Caption = 'Rotate designators on these layers:'
    Font.Charset = DEFAULT_CHARSET
    Font.Color = clWindowText
    Font.Height = -11
    Font.Name = 'MS Sans Serif'
    Font.Style = [fsBold]
    ParentFont = False
  end
  object Bevel1: TBevel
    Left = 8
    Top = 246
    Width = 324
    Height = 2
  end
  object LabelStatus: TLabel
    Left = 16
    Top = 296
    Width = 3
    Height = 13
  end
  object EditRotation: TEdit
    Left = 168
    Top = 16
    Width = 100
    Height = 21
    TabOrder = 0
    Text = '180'
  end
  object CheckListBoxLayers: TCheckListBox
    Left = 16
    Top = 70
    Width = 308
    Height = 140
    ItemHeight = 13
    TabOrder = 1
  end
  object CheckBoxSelectedOnly: TCheckBox
    Left = 16
    Top = 220
    Width = 200
    Height = 17
    Caption = 'Selected Components Only'
    TabOrder = 2
  end
  object ButtonRotate: TButton
    Left = 16
    Top = 258
    Width = 90
    Height = 30
    Caption = 'Rotate'
    Default = True
    TabOrder = 3
    OnClick = ButtonRotateClick
  end
  object ButtonClose: TButton
    Left = 120
    Top = 258
    Width = 90
    Height = 30
    Caption = 'Close'
    TabOrder = 4
    OnClick = ButtonCloseClick
  end
end
