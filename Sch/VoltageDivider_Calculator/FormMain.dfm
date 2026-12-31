object FormMain: TFormMain
  Left = 200
  Top = 100
  BorderStyle = bsDialog
  Caption = 'Voltage Divider Calculator'
  ClientHeight = 612
  ClientWidth = 480
  Color = clBtnFace
  Font.Charset = DEFAULT_CHARSET
  Font.Color = clWindowText
  Font.Height = -11
  Font.Name = 'Segoe UI'
  Font.Style = []
  OldCreateOrder = False
  Position = poScreenCenter
  PixelsPerInch = 96
  TextHeight = 13
  object PageControlMode: TPageControl
    Left = 8
    Top = 8
    Width = 232
    Height = 528
    ActivePage = TabSheetDivider
    TabOrder = 0
    object TabSheetDivider: TTabSheet
      Caption = 'Voltage Divider'
      object GroupBoxVoltage: TGroupBox
        Left = 4
        Top = 4
        Width = 220
        Height = 106
        Caption = ' Voltages '
        TabOrder = 0
        object LabelVin: TLabel
          Left = 12
          Top = 24
          Width = 80
          Height = 13
          Caption = 'Vtop (V):'
        end
        object LabelVout: TLabel
          Left = 12
          Top = 52
          Width = 90
          Height = 13
          Caption = 'Vdivider (V):'
        end
        object EditVin: TEdit
          Left = 120
          Top = 21
          Width = 88
          Height = 21
          TabOrder = 0
          Text = '12'
        end
        object EditVout: TEdit
          Left = 120
          Top = 49
          Width = 88
          Height = 21
          TabOrder = 1
          Text = '3.3'
        end
        object CheckBoxVtopAtLeast: TCheckBox
          Left = 12
          Top = 78
          Width = 200
          Height = 17
          Caption = 'Only results with Vtop >= target'
          TabOrder = 2
        end
      end
      object GroupBoxR1: TGroupBox
        Left = 4
        Top = 117
        Width = 220
        Height = 141
        Caption = ' R1 (Top Resistor) '
        TabOrder = 1
        object RadioButtonR1Schematic: TRadioButton
          Left = 12
          Top = 20
          Width = 95
          Height = 17
          Caption = 'From schematic'
          Checked = True
          TabOrder = 0
          TabStop = True
        end
        object RadioButtonR1Standard: TRadioButton
          Left = 112
          Top = 20
          Width = 100
          Height = 17
          Caption = 'Standard values'
          TabOrder = 1
        end
        object LabelR1Min: TLabel
          Left = 12
          Top = 50
          Width = 55
          Height = 13
          Caption = 'Min (ohms):'
        end
        object LabelR1Max: TLabel
          Left = 12
          Top = 78
          Width = 57
          Height = 13
          Caption = 'Max (ohms):'
        end
        object EditR1Min: TEdit
          Left = 120
          Top = 47
          Width = 88
          Height = 21
          TabOrder = 2
          Text = '10'
        end
        object EditR1Max: TEdit
          Left = 120
          Top = 75
          Width = 88
          Height = 21
          TabOrder = 3
          Text = '1000000'
        end
        object CheckBoxTwoR1: TCheckBox
          Left = 12
          Top = 106
          Width = 180
          Height = 17
          Caption = 'Use two resistors in series'
          TabOrder = 4
        end
      end
      object GroupBoxR2: TGroupBox
        Left = 4
        Top = 265
        Width = 220
        Height = 141
        Caption = ' R2 (Bottom Resistor) '
        TabOrder = 2
        object RadioButtonR2Schematic: TRadioButton
          Left = 12
          Top = 20
          Width = 95
          Height = 17
          Caption = 'From schematic'
          Checked = True
          TabOrder = 0
          TabStop = True
        end
        object RadioButtonR2Standard: TRadioButton
          Left = 112
          Top = 20
          Width = 100
          Height = 17
          Caption = 'Standard values'
          TabOrder = 1
        end
        object LabelR2Min: TLabel
          Left = 12
          Top = 50
          Width = 55
          Height = 13
          Caption = 'Min (ohms):'
        end
        object LabelR2Max: TLabel
          Left = 12
          Top = 78
          Width = 57
          Height = 13
          Caption = 'Max (ohms):'
        end
        object EditR2Min: TEdit
          Left = 120
          Top = 47
          Width = 88
          Height = 21
          TabOrder = 2
          Text = '10'
        end
        object EditR2Max: TEdit
          Left = 120
          Top = 75
          Width = 88
          Height = 21
          TabOrder = 3
          Text = '1000000'
        end
        object CheckBoxTwoR2: TCheckBox
          Left = 12
          Top = 106
          Width = 180
          Height = 17
          Caption = 'Use two resistors in series'
          TabOrder = 4
        end
      end
      object GroupBoxCurrent: TGroupBox
        Left = 4
        Top = 413
        Width = 220
        Height = 80
        Caption = ' Divider Current '
        TabOrder = 3
        object LabelMinCurrent: TLabel
          Left = 12
          Top = 24
          Width = 62
          Height = 13
          Caption = 'Min (uA):'
        end
        object EditMinCurrent: TEdit
          Left = 120
          Top = 21
          Width = 88
          Height = 21
          TabOrder = 0
          Text = '0'
        end
        object LabelCurrent: TLabel
          Left = 12
          Top = 49
          Width = 62
          Height = 13
          Caption = 'Max (mA):'
        end
        object EditMaxCurrent: TEdit
          Left = 120
          Top = 46
          Width = 88
          Height = 21
          TabOrder = 1
          Text = '5'
        end
      end
    end
    object TabSheetSum: TTabSheet
      Caption = 'Resistor Sum'
      object GroupBoxSumTarget: TGroupBox
        Left = 4
        Top = 4
        Width = 220
        Height = 85
        Caption = ' Target Resistance '
        TabOrder = 0
        object LabelSumTarget: TLabel
          Left = 12
          Top = 24
          Width = 100
          Height = 13
          Caption = 'Target (e.g. 21.5k):'
        end
        object LabelSumMaxDev: TLabel
          Left = 12
          Top = 52
          Width = 100
          Height = 13
          Caption = 'Max deviation (%):'
        end
        object EditSumTarget: TEdit
          Left = 120
          Top = 21
          Width = 88
          Height = 21
          TabOrder = 0
          Text = '21.5k'
        end
        object EditSumMaxDev: TEdit
          Left = 120
          Top = 49
          Width = 88
          Height = 21
          TabOrder = 1
          Text = '1'
        end
      end
      object GroupBoxSumCount: TGroupBox
        Left = 4
        Top = 96
        Width = 220
        Height = 70
        Caption = ' Number of Resistors '
        TabOrder = 1
        object CheckBoxSum2: TCheckBox
          Left = 12
          Top = 20
          Width = 180
          Height = 17
          Caption = 'Two resistors'
          Checked = True
          State = cbChecked
          TabOrder = 0
        end
        object CheckBoxSum3: TCheckBox
          Left = 12
          Top = 42
          Width = 180
          Height = 17
          Caption = 'Three resistors'
          TabOrder = 1
        end
      end
      object GroupBoxSumConn: TGroupBox
        Left = 4
        Top = 173
        Width = 220
        Height = 70
        Caption = ' Connection '
        TabOrder = 2
        object CheckBoxSumSeries: TCheckBox
          Left = 12
          Top = 20
          Width = 180
          Height = 17
          Caption = 'Series'
          Checked = True
          State = cbChecked
          TabOrder = 0
        end
        object CheckBoxSumParallel: TCheckBox
          Left = 12
          Top = 42
          Width = 180
          Height = 17
          Caption = 'Parallel'
          TabOrder = 1
        end
      end
      object GroupBoxSource: TGroupBox
        Left = 4
        Top = 250
        Width = 220
        Height = 70
        Caption = ' Resistor Source '
        TabOrder = 3
        object RadioButtonSchematic: TRadioButton
          Left = 12
          Top = 20
          Width = 180
          Height = 17
          Caption = 'From schematic project'
          Checked = True
          TabOrder = 0
        end
        object RadioButtonStandard: TRadioButton
          Left = 12
          Top = 42
          Width = 180
          Height = 17
          Caption = 'Standard values (1% E96)'
          TabOrder = 1
        end
      end
      object LabelSumNote: TLabel
        Left = 8
        Top = 328
        Width = 212
        Height = 80
        AutoSize = False
        WordWrap = True
        Caption = 'Finds every combination whose total is within the deviation of the target, sorted by deviation. Uses the Tolerance, Packages, Parameter Mapping and Ignore settings.'
        Font.Color = clGray
        ParentFont = False
      end
    end
    object TabSheetRC: TTabSheet
      Caption = 'RC Filter'
      object GroupBoxRCTarget: TGroupBox
        Left = 4
        Top = 4
        Width = 220
        Height = 113
        Caption = ' Target Rise Time '
        TabOrder = 0
        object LabelRCTarget: TLabel
          Left = 12
          Top = 24
          Width = 100
          Height = 13
          Caption = 'Target (e.g. 10us):'
        end
        object LabelRCLowPct: TLabel
          Left = 12
          Top = 52
          Width = 100
          Height = 13
          Caption = 'From (%):'
        end
        object LabelRCHighPct: TLabel
          Left = 12
          Top = 80
          Width = 100
          Height = 13
          Caption = 'To (%):'
        end
        object EditRCTarget: TEdit
          Left = 120
          Top = 21
          Width = 88
          Height = 21
          TabOrder = 0
          Text = '10us'
        end
        object EditRCLowPct: TEdit
          Left = 120
          Top = 49
          Width = 88
          Height = 21
          TabOrder = 1
          Text = '10'
        end
        object EditRCHighPct: TEdit
          Left = 120
          Top = 77
          Width = 88
          Height = 21
          TabOrder = 2
          Text = '90'
        end
      end
      object GroupBoxRCRes: TGroupBox
        Left = 4
        Top = 124
        Width = 220
        Height = 112
        Caption = ' R (Series Resistor) '
        TabOrder = 1
        object RadioButtonRCSchematic: TRadioButton
          Left = 12
          Top = 20
          Width = 95
          Height = 17
          Caption = 'From schematic'
          Checked = True
          TabOrder = 0
          TabStop = True
        end
        object RadioButtonRCStandard: TRadioButton
          Left = 112
          Top = 20
          Width = 100
          Height = 17
          Caption = 'Standard values'
          TabOrder = 1
        end
        object LabelRCResMin: TLabel
          Left = 12
          Top = 50
          Width = 100
          Height = 13
          Caption = 'Min (ohms):'
        end
        object LabelRCResMax: TLabel
          Left = 12
          Top = 78
          Width = 100
          Height = 13
          Caption = 'Max (ohms):'
        end
        object EditRCResMin: TEdit
          Left = 120
          Top = 47
          Width = 88
          Height = 21
          TabOrder = 2
          Text = '100'
        end
        object EditRCResMax: TEdit
          Left = 120
          Top = 75
          Width = 88
          Height = 21
          TabOrder = 3
          Text = '100k'
        end
      end
      object GroupBoxRCCap: TGroupBox
        Left = 4
        Top = 243
        Width = 220
        Height = 141
        Caption = ' C (Capacitor to Ground) '
        TabOrder = 2
        object LabelRCCapMin: TLabel
          Left = 12
          Top = 24
          Width = 100
          Height = 13
          Caption = 'Min (e.g. 100pF):'
        end
        object LabelRCCapMax: TLabel
          Left = 12
          Top = 52
          Width = 100
          Height = 13
          Caption = 'Max (e.g. 1uF):'
        end
        object LabelRCCapTol: TLabel
          Left = 12
          Top = 80
          Width = 100
          Height = 13
          Caption = 'Max tolerance (%):'
        end
        object LabelRCCapPrefix: TLabel
          Left = 12
          Top = 108
          Width = 100
          Height = 13
          Caption = 'ID starts with:'
        end
        object EditRCCapMin: TEdit
          Left = 120
          Top = 21
          Width = 88
          Height = 21
          TabOrder = 0
          Text = '10pF'
        end
        object EditRCCapMax: TEdit
          Left = 120
          Top = 49
          Width = 88
          Height = 21
          TabOrder = 1
          Text = '10uF'
        end
        object EditRCCapTol: TEdit
          Left = 120
          Top = 77
          Width = 88
          Height = 21
          TabOrder = 2
          Text = '20'
        end
        object EditRCCapPrefix: TEdit
          Left = 120
          Top = 105
          Width = 88
          Height = 21
          TabOrder = 3
          Text = 'CAP'
        end
      end
      object LabelRCNote: TLabel
        Left = 8
        Top = 391
        Width = 212
        Height = 80
        AutoSize = False
        WordWrap = True
        Caption = 'Lists the R and C pairs closest to the target. Capacitors always come from the schematic. Uses the Tolerance (for R), Packages, Parameter Mapping and Ignore settings.'
        Font.Color = clGray
        ParentFont = False
      end
    end
  end
  object GroupBoxStdTolerance: TGroupBox
    Left = 12
    Top = 543
    Width = 220
    Height = 55
    Caption = ' Tolerance '
    TabOrder = 1
    object LabelTolerance: TLabel
      Left = 12
      Top = 24
      Width = 72
      Height = 13
      Caption = 'Tolerance (%):'
    end
    object ComboBoxTolerance: TComboBox
      Left = 120
      Top = 21
      Width = 88
      Height = 21
      Style = csDropDownList
      ItemIndex = 0
      TabOrder = 0
      Text = '1 (E96)'
      Items.Strings = (
        '1 (E96)'
        '2 (E48)'
        '5 (E24)'
        '10 (E12)'
        '0.1 (E192)')
    end
  end
  object GroupBoxParams: TGroupBox
    Left = 248
    Top = 8
    Width = 220
    Height = 161
    Caption = ' Parameter Mapping '
    TabOrder = 2
    object LabelDescParam: TLabel
      Left = 12
      Top = 22
      Width = 60
      Height = 13
      Caption = 'Resistor ID:'
    end
    object LabelDescPrefix: TLabel
      Left = 12
      Top = 48
      Width = 75
      Height = 13
      Caption = 'ID starts with:'
    end
    object LabelValueParam: TLabel
      Left = 12
      Top = 74
      Width = 70
      Height = 13
      Caption = 'Value param:'
    end
    object LabelPkgParam: TLabel
      Left = 12
      Top = 100
      Width = 80
      Height = 13
      Caption = 'Package param:'
    end
    object LabelTolParam: TLabel
      Left = 12
      Top = 126
      Width = 80
      Height = 13
      Caption = 'Tolerance param:'
    end
    object ComboBoxDescParam: TComboBox
      Left = 100
      Top = 19
      Width = 108
      Height = 21
      Style = csDropDownList
      TabOrder = 0
    end
    object EditDescPrefix: TEdit
      Left = 100
      Top = 45
      Width = 108
      Height = 21
      TabOrder = 1
      Text = 'RES'
    end
    object ComboBoxValueParam: TComboBox
      Left = 100
      Top = 71
      Width = 108
      Height = 21
      Style = csDropDownList
      TabOrder = 2
    end
    object ComboBoxPkgParam: TComboBox
      Left = 100
      Top = 97
      Width = 108
      Height = 21
      Style = csDropDownList
      TabOrder = 3
    end
    object ComboBoxTolParam: TComboBox
      Left = 100
      Top = 123
      Width = 108
      Height = 21
      Style = csDropDownList
      TabOrder = 4
    end
  end
  object GroupBoxPackages: TGroupBox
    Left = 248
    Top = 176
    Width = 220
    Height = 135
    Caption = ' Include Packages '
    TabOrder = 3
    object CheckBox0201: TCheckBox
      Left = 12
      Top = 20
      Width = 80
      Height = 17
      Caption = '0201'
      TabOrder = 0
    end
    object CheckBox0402: TCheckBox
      Left = 12
      Top = 40
      Width = 80
      Height = 17
      Caption = '0402'
      Checked = True
      State = cbChecked
      TabOrder = 1
    end
    object CheckBox0603: TCheckBox
      Left = 12
      Top = 60
      Width = 80
      Height = 17
      Caption = '0603'
      Checked = True
      State = cbChecked
      TabOrder = 2
    end
    object CheckBox0805: TCheckBox
      Left = 12
      Top = 80
      Width = 80
      Height = 17
      Caption = '0805'
      Checked = True
      State = cbChecked
      TabOrder = 3
    end
    object CheckBox1206: TCheckBox
      Left = 12
      Top = 100
      Width = 80
      Height = 17
      Caption = '1206'
      TabOrder = 4
    end
    object CheckBox1210: TCheckBox
      Left = 115
      Top = 20
      Width = 80
      Height = 17
      Caption = '1210'
      TabOrder = 5
    end
    object CheckBox2010: TCheckBox
      Left = 115
      Top = 40
      Width = 80
      Height = 17
      Caption = '2010'
      TabOrder = 6
    end
    object CheckBox2512: TCheckBox
      Left = 115
      Top = 60
      Width = 80
      Height = 17
      Caption = '2512'
      TabOrder = 7
    end
    object CheckBoxOther: TCheckBox
      Left = 115
      Top = 80
      Width = 90
      Height = 17
      Caption = 'Other / TH'
      TabOrder = 8
    end
  end
  object GroupBoxIgnore: TGroupBox
    Left = 248
    Top = 318
    Width = 220
    Height = 75
    Caption = ' Ignore Resistor Values '
    TabOrder = 4
    object LabelIgnore: TLabel
      Left = 12
      Top = 18
      Width = 190
      Height = 13
      Caption = 'Comma-separated ohm values:'
    end
    object EditIgnoreList: TEdit
      Left = 12
      Top = 36
      Width = 196
      Height = 21
      TabOrder = 0
      Text = '0'
    end
  end
  object GroupBoxMaxResults: TGroupBox
    Left = 248
    Top = 400
    Width = 220
    Height = 55
    Caption = ' Max Results '
    TabOrder = 5
    object LabelMaxResults: TLabel
      Left = 12
      Top = 24
      Width = 77
      Height = 13
      Caption = 'Show top N:'
    end
    object EditMaxResults: TEdit
      Left = 120
      Top = 21
      Width = 88
      Height = 21
      TabOrder = 0
      Text = '100'
    end
  end
  object ButtonCalculate: TButton
    Left = 248
    Top = 568
    Width = 100
    Height = 30
    Caption = 'Calculate'
    Default = True
    ModalResult = 1
    TabOrder = 6
  end
  object ButtonCancel: TButton
    Left = 368
    Top = 568
    Width = 100
    Height = 30
    Caption = 'Cancel'
    Cancel = True
    ModalResult = 2
    TabOrder = 7
  end
end
