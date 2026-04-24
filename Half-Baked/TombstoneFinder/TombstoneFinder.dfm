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
    Width = 250
    Height = 13
    Caption = 'Double-click a row to jump to component.'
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
  object btnClose: TButton
    Left = 337
    Top = 468
    Width = 75
    Height = 25
    Cancel = True
    Caption = 'Close'
    TabOrder = 3
    OnClick = btnCloseClick
  end
end
