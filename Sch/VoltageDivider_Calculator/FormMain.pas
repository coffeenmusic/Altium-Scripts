{..............................................................................}
{ Form unit for Voltage Divider main input dialog                              }
{..............................................................................}

Unit FormMainUnit;

Interface

Uses
  Windows, Messages, SysUtils, Classes, Graphics, Controls, Forms, Dialogs,
  StdCtrls, ComCtrls;

Type
  TFormMain = class(TForm)
    PageControlMode      : TPageControl;
    TabSheetDivider      : TTabSheet;
    TabSheetSum          : TTabSheet;
    TabSheetRC           : TTabSheet;
    GroupBoxVoltage      : TGroupBox;
    LabelVin             : TLabel;
    LabelVout            : TLabel;
    EditVin              : TEdit;
    EditVout             : TEdit;
    CheckBoxVtopAtLeast  : TCheckBox;
    GroupBoxR1           : TGroupBox;
    RadioButtonR1Schematic : TRadioButton;
    RadioButtonR1Standard  : TRadioButton;
    LabelR1Min           : TLabel;
    LabelR1Max           : TLabel;
    EditR1Min            : TEdit;
    EditR1Max            : TEdit;
    CheckBoxTwoR1        : TCheckBox;
    GroupBoxR2           : TGroupBox;
    RadioButtonR2Schematic : TRadioButton;
    RadioButtonR2Standard  : TRadioButton;
    LabelR2Min           : TLabel;
    LabelR2Max           : TLabel;
    EditR2Min            : TEdit;
    EditR2Max            : TEdit;
    CheckBoxTwoR2        : TCheckBox;
    GroupBoxCurrent      : TGroupBox;
    LabelMinCurrent      : TLabel;
    EditMinCurrent       : TEdit;
    LabelCurrent         : TLabel;
    EditMaxCurrent       : TEdit;
    GroupBoxSumTarget    : TGroupBox;
    LabelSumTarget       : TLabel;
    LabelSumMaxDev       : TLabel;
    EditSumTarget        : TEdit;
    EditSumMaxDev        : TEdit;
    GroupBoxSumCount     : TGroupBox;
    CheckBoxSum2         : TCheckBox;
    CheckBoxSum3         : TCheckBox;
    GroupBoxSumConn      : TGroupBox;
    CheckBoxSumSeries    : TCheckBox;
    CheckBoxSumParallel  : TCheckBox;
    LabelSumNote         : TLabel;
    GroupBoxRCTarget     : TGroupBox;
    LabelRCTarget        : TLabel;
    LabelRCLowPct        : TLabel;
    LabelRCHighPct       : TLabel;
    EditRCTarget         : TEdit;
    EditRCLowPct         : TEdit;
    EditRCHighPct        : TEdit;
    GroupBoxRCRes        : TGroupBox;
    RadioButtonRCSchematic : TRadioButton;
    RadioButtonRCStandard  : TRadioButton;
    LabelRCResMin        : TLabel;
    LabelRCResMax        : TLabel;
    EditRCResMin         : TEdit;
    EditRCResMax         : TEdit;
    GroupBoxRCCap        : TGroupBox;
    LabelRCCapMin        : TLabel;
    LabelRCCapMax        : TLabel;
    LabelRCCapTol        : TLabel;
    LabelRCCapPrefix     : TLabel;
    EditRCCapMin         : TEdit;
    EditRCCapMax         : TEdit;
    EditRCCapTol         : TEdit;
    EditRCCapPrefix      : TEdit;
    LabelRCNote          : TLabel;
    GroupBoxStdTolerance : TGroupBox;
    LabelTolerance       : TLabel;
    ComboBoxTolerance    : TComboBox;
    GroupBoxParams       : TGroupBox;
    LabelDescParam       : TLabel;
    LabelDescPrefix      : TLabel;
    LabelValueParam      : TLabel;
    LabelPkgParam        : TLabel;
    ComboBoxDescParam    : TComboBox;
    EditDescPrefix       : TEdit;
    ComboBoxValueParam   : TComboBox;
    ComboBoxPkgParam     : TComboBox;
    GroupBoxPackages     : TGroupBox;
    CheckBox0201         : TCheckBox;
    CheckBox0402         : TCheckBox;
    CheckBox0603         : TCheckBox;
    CheckBox0805         : TCheckBox;
    CheckBox1206         : TCheckBox;
    CheckBox1210         : TCheckBox;
    CheckBox2010         : TCheckBox;
    CheckBox2512         : TCheckBox;
    CheckBoxOther        : TCheckBox;
    GroupBoxSource       : TGroupBox;
    RadioButtonSchematic : TRadioButton;
    RadioButtonStandard  : TRadioButton;
    GroupBoxIgnore       : TGroupBox;
    LabelIgnore          : TLabel;
    EditIgnoreList       : TEdit;
    GroupBoxMaxResults   : TGroupBox;
    LabelMaxResults      : TLabel;
    EditMaxResults       : TEdit;
    ButtonCalculate      : TButton;
    ButtonCancel         : TButton;
  End;

Var
  FormMain : TFormMain;

Implementation

{$R *.DFM}

End.
