object FormTombstone: TFormTombstone
  Left = 50
  Top = 50
  BorderStyle = bsDialog
  Caption = 'Tombstone Finder'
  ClientHeight = 500
  ClientWidth = 420
  Color = clBtnFace
  Font.Charset = DEFAULT_CHARSET
  Font.Color = clWindowText
  Font.Height = -11
  Font.Name = 'Tahoma'
  Font.Style = []
  OldCreateOrder = False
  Position = poScreenCenter
  PixelsPerInch = 96
  TextHeight = 13
  object lblLayer: TLabel
    Left = 8
    Top = 12
    Width = 33
    Height = 13
    Caption = 'Layer:'
  end
  object lblInfo: TLabel
    Left = 8
    Top = 38
    Width = 300
    Height = 13
    Caption = 'Select a layer and click Analyze.'
  end
  object lblHint: TLabel
    Left = 8
    Top = 472
    Width = 190
    Height = 13
    Caption = 'Double-click a row to zoom.'
  end
  object lblSeconds: TLabel
    Left = 240
    Top = 472
    Width = 16
    Height = 13
    Caption = 'sec'
  end
  object cbLayer: TComboBox
    Left = 48
    Top = 8
    Width = 130
    Height = 21
    Style = csDropDownList
    TabOrder = 0
  end
  object btnRun: TButton
    Left = 188
    Top = 7
    Width = 75
    Height = 25
    Caption = 'Analyze'
    TabOrder = 1
    OnClick = btnRunClick
  end
  object StringGrid: TStringGrid
    Left = 8
    Top = 55
    Width = 404
    Height = 405
    ColCount = 2
    DefaultColWidth = 200
    FixedCols = 0
    RowCount = 2
    Options = [goFixedVertLine, goFixedHorzLine, goVertLine, goHorzLine, goColSizing, goRowSelect]
    ScrollBars = ssVertical
    TabOrder = 2
    OnDblClick = StringGridDblClick
  end
  object txtHideSeconds: TEdit
    Left = 205
    Top = 469
    Width = 30
    Height = 21
    TabOrder = 3
    Text = '10'
  end
  object btnHide: TButton
    Left = 262
    Top = 468
    Width = 65
    Height = 25
    Caption = 'Hide'
    TabOrder = 4
    OnClick = btnHideClick
  end
  object btnClose: TButton
    Left = 337
    Top = 468
    Width = 75
    Height = 25
    Cancel = True
    Caption = 'Close'
    TabOrder = 5
    OnClick = btnCloseClick
  end
end
