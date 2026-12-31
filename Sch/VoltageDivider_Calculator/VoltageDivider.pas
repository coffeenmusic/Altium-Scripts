{..............................................................................}
{ Voltage Divider Calculator for Altium Designer                               }
{                                                                              }
{ Reads resistor values from the current schematic project (filtered by        }
{ package size) or generates standard E-series values, then calculates         }
{ all R1/R2 combinations for a target voltage divider. R1 and R2 each choose   }
{ their own source, so one side can stay on a value already in the design.     }
{ The RC Filter tab pairs resistors with the schematic's capacitors to get     }
{ closest to a target rise time.                                               }
{                                                                              }
{ Entry Points:                                                                }
{   Run       - Shows settings form, calculates, displays results              }
{                                                                              }
{ On first launch, the script scans the schematic for all parameter names      }
{ and lets the user map which parameter holds:                                 }
{   - Resistor identification (e.g. DESCRIPTION starts with "RES")             }
{   - Resistance value (e.g. VALUE = "10k")                                    }
{   - Package size (e.g. PKG_STYLE = "0603")                                   }
{ These selections are saved in an INI file for future runs.                   }
{                                                                              }
{ Created with assistance from Claude AI                                       }
{..............................................................................}

Var
    SettingsFilePath   : String;
    AllParameterNames  : TStringList;

    // Working arrays for the calculations. They live here because a DelphiScript
    // function with local arrays can lose its return value, which made the
    // results window fail to open.
    ArrDeltaVin        : Array[0..10000] Of Double;
    ArrDeltaVout       : Array[0..10000] Of Double;
    ArrVin             : Array[0..10000] Of Double;
    ArrVout            : Array[0..10000] Of Double;
    ArrR1              : Array[0..10000] Of Double;
    ArrR1b             : Array[0..10000] Of Double;
    ArrR2              : Array[0..10000] Of Double;
    ArrR2b             : Array[0..10000] Of Double;
    ArrCurrent         : Array[0..10000] Of Double;
    ArrVoutPct         : Array[0..10000] Of Double;
    ArrRatio           : Array[0..10000] Of Double;
    Vals               : Array[0..10000] Of Double;      // Resistor Sum

{..............................................................................}
{ Math helper: natural log                                                     }
{..............................................................................}
Function LnSafe(X : Double) : Double;
Begin
    If X > 0 Then
        Result := Ln(X)
    Else
        Result := 0;
End;

{..............................................................................}
{ Math helper: log base 10                                                     }
{..............................................................................}
Function Log10(X : Double) : Double;
Begin
    Result := LnSafe(X) / LnSafe(10);
End;

{..............................................................................}
{ Math helper: power function                                                  }
{..............................................................................}
Function Power(Base, Exponent : Double) : Double;
Begin
    If Base > 0 Then
        Result := Exp(Exponent * Ln(Base))
    Else
        Result := 0;
End;

{..............................................................................}
{ Math helper: floor function                                                  }
{..............................................................................}
Function Floor(X : Double) : Integer;
Begin
    Result := Trunc(X);
    If (X < 0) And (Frac(X) <> 0) Then
        Result := Result - 1;
End;

{..............................................................................}
{ Round a number to N significant figures                                      }
{..............................................................................}
Function RoundToSigFigs(Num : Double; SigFigs : Integer) : Double;
Var
    D : Integer;
Begin
    If Num = 0 Then
    Begin
        Result := 0;
        Exit;
    End;
    D := SigFigs - Floor(Log10(Abs(Num))) - 1;
    Result := Round(Num * Power(10, D)) / Power(10, D);
End;

{..............................................................................}
{ Format a resistance value as a human-readable string                         }
{..............................................................................}
Function FormatResistance(Value : Double) : String;
Begin
    If Value = 0 Then
        Result := '0'
    Else If Value >= 1000000 Then
        Result := FormatFloat('0.###', Value / 1000000) + 'M'
    Else If Value >= 1000 Then
        Result := FormatFloat('0.###', Value / 1000) + 'k'
    Else
        Result := FormatFloat('0.###', Value);
End;

{..............................................................................}
{ Parse a resistance string like "10k", "4.7M", "100" to ohms                 }
{..............................................................................}
Function ParseResistanceValue(S : String) : Double;
Var
    Multiplier : Double;
    KPos, MPos : Integer;
Begin
    Result := -1;
    S := Trim(S);
    If S = '' Then Exit;
    If Pos('JUMPER', UpperCase(S)) > 0 Then Exit;

    S := UpperCase(S);

    // Remove trailing 'OHM', 'OHMS'
    S := StringReplace(S, 'OHMS', '', rfReplaceAll);
    S := StringReplace(S, 'OHM', '', rfReplaceAll);
    S := Trim(S);

    Multiplier := 1;
    KPos := Pos('K', S);
    MPos := Pos('M', S);

    If (MPos > 0) And (Pos('MEG', S) > 0) Then
    Begin
        Multiplier := 1000000;
        S := StringReplace(S, 'MEG', '', rfReplaceAll);
        S := StringReplace(S, 'M', '.', rfReplaceAll);
    End
    Else If MPos > 0 Then
    Begin
        Multiplier := 1000000;
        If (MPos > 1) And (MPos < Length(S)) Then
            S := Copy(S, 1, MPos - 1) + '.' + Copy(S, MPos + 1, Length(S) - MPos)
        Else
            S := StringReplace(S, 'M', '', rfReplaceAll);
    End
    Else If KPos > 0 Then
    Begin
        Multiplier := 1000;
        If (KPos > 1) And (KPos < Length(S)) Then
            S := Copy(S, 1, KPos - 1) + '.' + Copy(S, KPos + 1, Length(S) - KPos)
        Else
            S := StringReplace(S, 'K', '', rfReplaceAll);
    End
    Else If Pos('R', S) > 0 Then
    Begin
        Multiplier := 1;
        If (Pos('R', S) > 1) And (Pos('R', S) < Length(S)) Then
            S := Copy(S, 1, Pos('R', S) - 1) + '.' + Copy(S, Pos('R', S) + 1, Length(S) - Pos('R', S))
        Else
            S := StringReplace(S, 'R', '', rfReplaceAll);
    End;

    S := Trim(S);
    Result := StrToFloatDef(S, -1);
    If Result >= 0 Then
        Result := Result * Multiplier;
End;

{..............................................................................}
{ Parse a tolerance string and return the percent value.                       }
{ Handles compound strings like "0.1%, 10ppm/C" by finding the first "%" and   }
{ extracting the numeric token immediately preceding it.                       }
{ Returns -1 if input is empty or unparseable.                                 }
{..............................................................................}
Function ParseTolerancePercent(S : String) : Double;
Var
    PercentPos, StartPos : Integer;
    NumStr               : String;
    Ch                   : String;
Begin
    Result := -1;
    S := Trim(S);
    If S = '' Then Exit;

    PercentPos := Pos('%', S);
    If PercentPos = 0 Then
    Begin
        // No "%" found - try parsing the whole string as a number
        Result := StrToFloatDef(S, -1);
        Exit;
    End;

    // Walk backwards from "%" collecting digits and dots
    StartPos := PercentPos - 1;
    While StartPos >= 1 Do
    Begin
        Ch := Copy(S, StartPos, 1);
        If ((Ch >= '0') And (Ch <= '9')) Or (Ch = '.') Then
            Dec(StartPos)
        Else
            Break;
    End;

    NumStr := Trim(Copy(S, StartPos + 1, PercentPos - StartPos - 1));
    If NumStr = '' Then Exit;
    Result := StrToFloatDef(NumStr, -1);
End;

{..............................................................................}
{ Parse a number with an SI prefix and unit: "0.1uF", "4n7", "10 us", "0.33F". }
{ UnitLetter is 'F' or 'S'. Returns -1 if it does not parse, which includes a   }
{ bare number: without a prefix or unit there is no telling what was meant.    }
{..............................................................................}
Function ParseEngValue(S, UnitLetter : String) : Double;
Var
    I        : Integer;
    NumStr   : String;
    Decimals : String;
    Ch       : String;
    Mult     : Double;
    V        : Double;
Begin
    Result := -1;
    S := UpperCase(Trim(S));

    NumStr := '';
    I := 1;
    While (I <= Length(S)) And (Pos(Copy(S, I, 1), '0123456789.') > 0) Do
    Begin
        NumStr := NumStr + Copy(S, I, 1);
        Inc(I);
    End;
    While (I <= Length(S)) And (Copy(S, I, 1) = ' ') Do
        Inc(I);

    Ch := Copy(S, I, 1);
    If Ch = 'P' Then                              Mult := 0.000000000001
    Else If Ch = 'N' Then                         Mult := 0.000000001
    Else If (Ch = 'U') Or (Ch = Chr(181)) Then    Mult := 0.000001      // 181 = micro sign
    Else If Ch = 'M' Then                         Mult := 0.001
    Else If Ch = UnitLetter Then                  Mult := 1
    Else Exit;

    If Ch <> UnitLetter Then
    Begin
        // Digits straight after the prefix are decimals: 4u7 = 4.7u
        Inc(I);
        Decimals := '';
        While (I <= Length(S)) And (Pos(Copy(S, I, 1), '0123456789') > 0) Do
        Begin
            Decimals := Decimals + Copy(S, I, 1);
            Inc(I);
        End;
        If Decimals <> '' Then NumStr := NumStr + '.' + Decimals;

        // Then only the unit, a separator or the end ("1 min" is not 1 ms)
        Ch := Copy(S, I, 1);
        If (Ch <> '') And (Ch <> UnitLetter) And (Ch <> ' ') And (Ch <> ',') Then Exit;
    End;

    V := StrToFloatDef(NumStr, -1);
    If V >= 0 Then Result := V * Mult;
End;

{..............................................................................}
{ Parse a capacitance to pF, or -1. Capacitors are carried in pF because the   }
{ value lists keep two decimals.                                               }
{..............................................................................}
Function ParseCapacitancePF(S : String) : Double;
Begin
    Result := ParseEngValue(S, 'F');
    If Result >= 0 Then
        Result := Result * 1000000000000;
End;

{..............................................................................}
{ Format a capacitance in pF the way the library does: 470pF, 0.01uF, 10uF     }
{..............................................................................}
Function FormatCapacitance(ValuePF : Double) : String;
Begin
    If ValuePF >= 10000 Then
        Result := FormatFloat('0.####', ValuePF / 1000000) + 'uF'
    Else
        Result := FormatFloat('0.##', ValuePF) + 'pF';
End;

{..............................................................................}
{ Map the Tolerance combo box index to its percent value                       }
{..............................................................................}
Function GetToleranceFromIndex(Idx : Integer) : Double;
Begin
    If Idx = 1 Then       Result := 2.0
    Else If Idx = 2 Then  Result := 5.0
    Else If Idx = 3 Then  Result := 10.0
    Else If Idx = 4 Then  Result := 0.1
    Else                  Result := 1.0;
End;

{..............................................................................}
{ Helper: check if a string exists in a StringList (case-insensitive)          }
{..............................................................................}
Function StringExistsInList(AList : TStringList; AString : String) : Boolean;
Var
    I : Integer;
Begin
    Result := False;
    For I := 0 To AList.Count - 1 Do
    Begin
        If UpperCase(AList.Strings[I]) = UpperCase(AString) Then
        Begin
            Result := True;
            Exit;
        End;
    End;
End;

{..............................................................................}
{ Get a component parameter value by name                                      }
{..............................................................................}
Function GetParameterValue(AComponent : ISch_Component; ParamName : String) : String;
Var
    PIterator  : ISch_Iterator;
    Parameter  : ISch_Parameter;
    UpperParam : String;
Begin
    Result := '';
    UpperParam := UpperCase(ParamName);

    // Handle DESIGNATOR as a built-in property
    If UpperParam = 'DESIGNATOR' Then
    Begin
        Result := AComponent.Designator.Text;
        Exit;
    End;

    // Handle COMMENT as a built-in property
    If UpperParam = 'COMMENT' Then
    Begin
        If AComponent.Comment <> Nil Then
            Result := AComponent.Comment.Text;
        Exit;
    End;

    // Search user-defined parameters (covers DESCRIPTION, VALUE, PKG_STYLE, etc.)
    PIterator := AComponent.SchIterator_Create;
    PIterator.AddFilter_ObjectSet(MkSet(eParameter));
    Try
        Parameter := PIterator.FirstSchObject;
        While Parameter <> Nil Do
        Begin
            If UpperCase(Parameter.Name) = UpperParam Then
            Begin
                Result := Parameter.Text;
                AComponent.SchIterator_Destroy(PIterator);
                Exit;
            End;
            Parameter := PIterator.NextSchObject;
        End;
    Finally
        AComponent.SchIterator_Destroy(PIterator);
    End;

    // Fallback for DESCRIPTION: try the built-in ComponentDescription
    If (UpperParam = 'DESCRIPTION') And (Result = '') Then
        Result := AComponent.ComponentDescription;
End;

{..............................................................................}
{ Get the INI settings file path (same directory as current project)           }
{..............................................................................}
Function GetSettingsFilePath : String;
Var
    Project     : IProject;
    ProjectPath : String;
Begin
    Result := '';
    Project := GetWorkspace.DM_FocusedProject;
    If Project <> Nil Then
    Begin
        ProjectPath := ExtractFilePath(Project.DM_ProjectFullPath);
        Result := ProjectPath + 'VoltageDivider.ini';
    End;
End;

{..............................................................................}
{ Collect all parameter names from all schematic sheets in the project         }
{..............................................................................}
Procedure CollectAllParameterNames;
Var
    I           : Integer;
    Project     : IProject;
    Doc         : IDocument;
    SchDoc      : ISch_Document;
    Iterator    : ISch_Iterator;
    PIterator   : ISch_Iterator;
    AComponent  : ISch_Component;
    Parameter   : ISch_Parameter;
Begin
    AllParameterNames := TStringList.Create;

    Project := GetWorkspace.DM_FocusedProject;
    If Project = Nil Then Exit;

    Project.DM_Compile;

    For I := 0 To Project.DM_LogicalDocumentCount - 1 Do
    Begin
        Doc := Project.DM_LogicalDocuments(I);
        If Doc.DM_DocumentKind = 'SCH' Then
        Begin
            Client.OpenDocument('SCH', Doc.DM_FullPath);
            SchDoc := SchServer.GetSchDocumentByPath(Doc.DM_FullPath);

            If SchDoc <> Nil Then
            Begin
                // Add built-in properties once
                If Not StringExistsInList(AllParameterNames, 'Designator') Then
                    AllParameterNames.Add('Designator');
                If Not StringExistsInList(AllParameterNames, 'Comment') Then
                    AllParameterNames.Add('Comment');
                If Not StringExistsInList(AllParameterNames, 'Description') Then
                    AllParameterNames.Add('Description');

                Iterator := SchDoc.SchIterator_Create;
                Iterator.AddFilter_ObjectSet(MkSet(eSchComponent));

                AComponent := Iterator.FirstSchObject;
                While AComponent <> Nil Do
                Begin
                    // Iterate user-defined parameters
                    PIterator := AComponent.SchIterator_Create;
                    PIterator.AddFilter_ObjectSet(MkSet(eParameter));

                    Parameter := PIterator.FirstSchObject;
                    While Parameter <> Nil Do
                    Begin
                        If Not StringExistsInList(AllParameterNames, Parameter.Name) Then
                            AllParameterNames.Add(Parameter.Name);
                        Parameter := PIterator.NextSchObject;
                    End;
                    AComponent.SchIterator_Destroy(PIterator);

                    AComponent := Iterator.NextSchObject;
                End;
                SchDoc.SchIterator_Destroy(Iterator);
            End;
        End;
    End;

    AllParameterNames.Sort;
End;

{..............................................................................}
{ Select a combo box item by text (case-insensitive), returns True if found    }
{..............................................................................}
Function SelectComboItem(Combo : TComboBox; ItemText : String) : Boolean;
Var
    I : Integer;
Begin
    Result := False;
    For I := 0 To Combo.Items.Count - 1 Do
    Begin
        If UpperCase(Combo.Items[I]) = UpperCase(ItemText) Then
        Begin
            Combo.ItemIndex := I;
            Result := True;
            Exit;
        End;
    End;
End;

{..............................................................................}
{ Populate the parameter mapping combo boxes                                   }
{..............................................................................}
Procedure PopulateParamComboBoxes;
Var
    I : Integer;
Begin
    FormMain.ComboBoxDescParam.Clear;
    FormMain.ComboBoxValueParam.Clear;
    FormMain.ComboBoxPkgParam.Clear;
    FormMain.ComboBoxTolParam.Clear;

    For I := 0 To AllParameterNames.Count - 1 Do
    Begin
        FormMain.ComboBoxDescParam.Items.Add(AllParameterNames.Strings[I]);
        FormMain.ComboBoxValueParam.Items.Add(AllParameterNames.Strings[I]);
        FormMain.ComboBoxPkgParam.Items.Add(AllParameterNames.Strings[I]);
        FormMain.ComboBoxTolParam.Items.Add(AllParameterNames.Strings[I]);
    End;
End;

{..............................................................................}
{ Save user settings to INI file                                               }
{..............................................................................}
Procedure SaveSettings;
Var
    IniFile : TIniFile;
Begin
    If SettingsFilePath = '' Then Exit;

    IniFile := TIniFile.Create(SettingsFilePath);
    Try
        // Parameter mapping
        If FormMain.ComboBoxDescParam.ItemIndex >= 0 Then
            IniFile.WriteString('ParamMapping', 'DescParam', FormMain.ComboBoxDescParam.Text);
        IniFile.WriteString('ParamMapping', 'DescPrefix', FormMain.EditDescPrefix.Text);
        If FormMain.ComboBoxValueParam.ItemIndex >= 0 Then
            IniFile.WriteString('ParamMapping', 'ValueParam', FormMain.ComboBoxValueParam.Text);
        If FormMain.ComboBoxPkgParam.ItemIndex >= 0 Then
            IniFile.WriteString('ParamMapping', 'PkgParam', FormMain.ComboBoxPkgParam.Text);
        If FormMain.ComboBoxTolParam.ItemIndex >= 0 Then
            IniFile.WriteString('ParamMapping', 'TolParam', FormMain.ComboBoxTolParam.Text);

        // Voltages
        IniFile.WriteString('Voltages', 'Vin', FormMain.EditVin.Text);
        IniFile.WriteString('Voltages', 'Vout', FormMain.EditVout.Text);
        IniFile.WriteBool('Voltages', 'AtLeastVtop', FormMain.CheckBoxVtopAtLeast.Checked);

        // R1
        IniFile.WriteBool('R1', 'UseSchematic', FormMain.RadioButtonR1Schematic.Checked);
        IniFile.WriteString('R1', 'Min', FormMain.EditR1Min.Text);
        IniFile.WriteString('R1', 'Max', FormMain.EditR1Max.Text);
        IniFile.WriteBool('R1', 'TwoResistors', FormMain.CheckBoxTwoR1.Checked);

        // R2
        IniFile.WriteBool('R2', 'UseSchematic', FormMain.RadioButtonR2Schematic.Checked);
        IniFile.WriteString('R2', 'Min', FormMain.EditR2Min.Text);
        IniFile.WriteString('R2', 'Max', FormMain.EditR2Max.Text);
        IniFile.WriteBool('R2', 'TwoResistors', FormMain.CheckBoxTwoR2.Checked);

        // Current
        IniFile.WriteString('Current', 'MinCurrent_uA', FormMain.EditMinCurrent.Text);
        IniFile.WriteString('Current', 'MaxCurrent', FormMain.EditMaxCurrent.Text);

        // Resistor Sum tab
        IniFile.WriteString('Sum', 'Target', FormMain.EditSumTarget.Text);
        IniFile.WriteString('Sum', 'MaxDevPct', FormMain.EditSumMaxDev.Text);
        If FormMain.CheckBoxSum2.Checked Then IniFile.WriteString('Sum', 'Use2', '1') Else IniFile.WriteString('Sum', 'Use2', '0');
        If FormMain.CheckBoxSum3.Checked Then IniFile.WriteString('Sum', 'Use3', '1') Else IniFile.WriteString('Sum', 'Use3', '0');
        If FormMain.CheckBoxSumSeries.Checked Then IniFile.WriteString('Sum', 'Series', '1') Else IniFile.WriteString('Sum', 'Series', '0');
        If FormMain.CheckBoxSumParallel.Checked Then IniFile.WriteString('Sum', 'Parallel', '1') Else IniFile.WriteString('Sum', 'Parallel', '0');

        // RC Filter tab
        IniFile.WriteString('RC', 'Target', FormMain.EditRCTarget.Text);
        IniFile.WriteString('RC', 'LowPct', FormMain.EditRCLowPct.Text);
        IniFile.WriteString('RC', 'HighPct', FormMain.EditRCHighPct.Text);
        IniFile.WriteBool('RC', 'UseSchematic', FormMain.RadioButtonRCSchematic.Checked);
        IniFile.WriteString('RC', 'ResMin', FormMain.EditRCResMin.Text);
        IniFile.WriteString('RC', 'ResMax', FormMain.EditRCResMax.Text);
        IniFile.WriteString('RC', 'CapMin', FormMain.EditRCCapMin.Text);
        IniFile.WriteString('RC', 'CapMax', FormMain.EditRCCapMax.Text);
        IniFile.WriteString('RC', 'CapTolPct', FormMain.EditRCCapTol.Text);
        IniFile.WriteString('RC', 'CapPrefix', FormMain.EditRCCapPrefix.Text);

        IniFile.WriteString('UI', 'ActiveTab', IntToStr(FormMain.PageControlMode.ActivePageIndex));

        // Packages
        IniFile.WriteBool('Packages', '0201', FormMain.CheckBox0201.Checked);
        IniFile.WriteBool('Packages', '0402', FormMain.CheckBox0402.Checked);
        IniFile.WriteBool('Packages', '0603', FormMain.CheckBox0603.Checked);
        IniFile.WriteBool('Packages', '0805', FormMain.CheckBox0805.Checked);
        IniFile.WriteBool('Packages', '1206', FormMain.CheckBox1206.Checked);
        IniFile.WriteBool('Packages', '1210', FormMain.CheckBox1210.Checked);
        IniFile.WriteBool('Packages', '2010', FormMain.CheckBox2010.Checked);
        IniFile.WriteBool('Packages', '2512', FormMain.CheckBox2512.Checked);
        IniFile.WriteBool('Packages', 'Other', FormMain.CheckBoxOther.Checked);

        // Source
        IniFile.WriteBool('Source', 'UseSchematic', FormMain.RadioButtonSchematic.Checked);

        // Tolerance
        IniFile.WriteInteger('Source', 'ToleranceIndex', FormMain.ComboBoxTolerance.ItemIndex);

        // Ignore list
        IniFile.WriteString('Ignore', 'Values', FormMain.EditIgnoreList.Text);

        // Max results
        IniFile.WriteString('Results', 'MaxResults', FormMain.EditMaxResults.Text);
    Finally
        IniFile.Free;
    End;
End;

{..............................................................................}
{ Load user settings from INI file                                             }
{..............................................................................}
Procedure LoadSettings;
Var
    IniFile        : TIniFile;
    SavedDescParam : String;
    SavedValueParam: String;
    SavedPkgParam  : String;
    SavedTolParam  : String;
Begin
    If SettingsFilePath = '' Then Exit;
    If Not FileExists(SettingsFilePath) Then
    Begin
        // No INI yet - try to auto-detect defaults from scanned parameters
        SelectComboItem(FormMain.ComboBoxDescParam, 'DESCRIPTION');
        SelectComboItem(FormMain.ComboBoxValueParam, 'VALUE');
        SelectComboItem(FormMain.ComboBoxPkgParam, 'PKG_STYLE');
        SelectComboItem(FormMain.ComboBoxTolParam, 'TOLERANCE');
        Exit;
    End;

    IniFile := TIniFile.Create(SettingsFilePath);
    Try
        // Parameter mapping - read saved names and select them in combos
        SavedDescParam := IniFile.ReadString('ParamMapping', 'DescParam', 'DESCRIPTION');
        FormMain.EditDescPrefix.Text := IniFile.ReadString('ParamMapping', 'DescPrefix', 'RES');
        SavedValueParam := IniFile.ReadString('ParamMapping', 'ValueParam', 'VALUE');
        SavedPkgParam := IniFile.ReadString('ParamMapping', 'PkgParam', 'PKG_STYLE');
        SavedTolParam := IniFile.ReadString('ParamMapping', 'TolParam', 'TOLERANCE');

        SelectComboItem(FormMain.ComboBoxDescParam, SavedDescParam);
        SelectComboItem(FormMain.ComboBoxValueParam, SavedValueParam);
        SelectComboItem(FormMain.ComboBoxPkgParam, SavedPkgParam);
        SelectComboItem(FormMain.ComboBoxTolParam, SavedTolParam);

        // Voltages
        FormMain.EditVin.Text  := IniFile.ReadString('Voltages', 'Vin', '12');
        FormMain.EditVout.Text := IniFile.ReadString('Voltages', 'Vout', '3.3');
        FormMain.CheckBoxVtopAtLeast.Checked := IniFile.ReadBool('Voltages', 'AtLeastVtop', False);

        // R1
        FormMain.EditR1Min.Text      := IniFile.ReadString('R1', 'Min', '10');
        FormMain.EditR1Max.Text      := IniFile.ReadString('R1', 'Max', '1000000');
        FormMain.CheckBoxTwoR1.Checked := IniFile.ReadBool('R1', 'TwoResistors', False);

        // R2
        FormMain.EditR2Min.Text      := IniFile.ReadString('R2', 'Min', '10');
        FormMain.EditR2Max.Text      := IniFile.ReadString('R2', 'Max', '1000000');
        FormMain.CheckBoxTwoR2.Checked := IniFile.ReadBool('R2', 'TwoResistors', False);

        // Current
        FormMain.EditMinCurrent.Text := IniFile.ReadString('Current', 'MinCurrent_uA', '0');
        FormMain.EditMaxCurrent.Text := IniFile.ReadString('Current', 'MaxCurrent', '5');

        // Resistor Sum tab
        FormMain.EditSumTarget.Text := IniFile.ReadString('Sum', 'Target', '21.5k');
        FormMain.EditSumMaxDev.Text := IniFile.ReadString('Sum', 'MaxDevPct', '1');
        FormMain.CheckBoxSum2.Checked := (IniFile.ReadString('Sum', 'Use2', '1') = '1');
        FormMain.CheckBoxSum3.Checked := (IniFile.ReadString('Sum', 'Use3', '0') = '1');
        FormMain.CheckBoxSumSeries.Checked := (IniFile.ReadString('Sum', 'Series', '1') = '1');
        FormMain.CheckBoxSumParallel.Checked := (IniFile.ReadString('Sum', 'Parallel', '0') = '1');

        // RC Filter tab
        FormMain.EditRCTarget.Text    := IniFile.ReadString('RC', 'Target', '10us');
        FormMain.EditRCLowPct.Text    := IniFile.ReadString('RC', 'LowPct', '10');
        FormMain.EditRCHighPct.Text   := IniFile.ReadString('RC', 'HighPct', '90');
        FormMain.RadioButtonRCSchematic.Checked := IniFile.ReadBool('RC', 'UseSchematic', True);
        FormMain.RadioButtonRCStandard.Checked  := Not FormMain.RadioButtonRCSchematic.Checked;
        FormMain.EditRCResMin.Text    := IniFile.ReadString('RC', 'ResMin', '100');
        FormMain.EditRCResMax.Text    := IniFile.ReadString('RC', 'ResMax', '100k');
        FormMain.EditRCCapMin.Text    := IniFile.ReadString('RC', 'CapMin', '10pF');
        FormMain.EditRCCapMax.Text    := IniFile.ReadString('RC', 'CapMax', '10uF');
        FormMain.EditRCCapTol.Text    := IniFile.ReadString('RC', 'CapTolPct', '20');
        FormMain.EditRCCapPrefix.Text := IniFile.ReadString('RC', 'CapPrefix', 'CAP');

        FormMain.PageControlMode.ActivePageIndex := StrToIntDef(IniFile.ReadString('UI', 'ActiveTab', '0'), 0);

        // Packages
        FormMain.CheckBox0201.Checked := IniFile.ReadBool('Packages', '0201', False);
        FormMain.CheckBox0402.Checked := IniFile.ReadBool('Packages', '0402', True);
        FormMain.CheckBox0603.Checked := IniFile.ReadBool('Packages', '0603', True);
        FormMain.CheckBox0805.Checked := IniFile.ReadBool('Packages', '0805', True);
        FormMain.CheckBox1206.Checked := IniFile.ReadBool('Packages', '1206', False);
        FormMain.CheckBox1210.Checked := IniFile.ReadBool('Packages', '1210', False);
        FormMain.CheckBox2010.Checked := IniFile.ReadBool('Packages', '2010', False);
        FormMain.CheckBox2512.Checked := IniFile.ReadBool('Packages', '2512', False);
        FormMain.CheckBoxOther.Checked := IniFile.ReadBool('Packages', 'Other', False);

        // Source
        FormMain.RadioButtonSchematic.Checked := IniFile.ReadBool('Source', 'UseSchematic', True);
        FormMain.RadioButtonStandard.Checked  := Not FormMain.RadioButtonSchematic.Checked;

        // Per-side divider sources; INI files from before they existed fall
        // back to the shared source so the divider behaves as it did
        FormMain.RadioButtonR1Schematic.Checked := IniFile.ReadBool('R1', 'UseSchematic', FormMain.RadioButtonSchematic.Checked);
        FormMain.RadioButtonR1Standard.Checked  := Not FormMain.RadioButtonR1Schematic.Checked;
        FormMain.RadioButtonR2Schematic.Checked := IniFile.ReadBool('R2', 'UseSchematic', FormMain.RadioButtonSchematic.Checked);
        FormMain.RadioButtonR2Standard.Checked  := Not FormMain.RadioButtonR2Schematic.Checked;

        // Tolerance
        FormMain.ComboBoxTolerance.ItemIndex := IniFile.ReadInteger('Source', 'ToleranceIndex', 0);

        // Ignore list
        FormMain.EditIgnoreList.Text := IniFile.ReadString('Ignore', 'Values', '0');

        // Max results
        FormMain.EditMaxResults.Text := IniFile.ReadString('Results', 'MaxResults', '100');
    Finally
        IniFile.Free;
    End;
End;

{..............................................................................}
{ Build the list of allowed packages from the form checkboxes                  }
{..............................................................................}
Function BuildPackageFilter : TStringList;
Begin
    Result := TStringList.Create;
    If FormMain.CheckBox0201.Checked Then Result.Add('0201');
    If FormMain.CheckBox0402.Checked Then Result.Add('0402');
    If FormMain.CheckBox0603.Checked Then Result.Add('0603');
    If FormMain.CheckBox0805.Checked Then Result.Add('0805');
    If FormMain.CheckBox1206.Checked Then Result.Add('1206');
    If FormMain.CheckBox1210.Checked Then Result.Add('1210');
    If FormMain.CheckBox2010.Checked Then Result.Add('2010');
    If FormMain.CheckBox2512.Checked Then Result.Add('2512');
End;

{..............................................................................}
{ Check if a package matches the filter                                        }
{..............................................................................}
Function PackageMatchesFilter(PkgStyle : String; AllowedPkgs : TStringList; AllowOther : Boolean) : Boolean;
Var
    I : Integer;
Begin
    Result := False;
    PkgStyle := UpperCase(Trim(PkgStyle));

    For I := 0 To AllowedPkgs.Count - 1 Do
    Begin
        If Pos(AllowedPkgs.Strings[I], PkgStyle) > 0 Then
        Begin
            Result := True;
            Exit;
        End;
    End;

    If AllowOther Then
    Begin
        If (Pos('0201', PkgStyle) = 0) And (Pos('0402', PkgStyle) = 0) And
           (Pos('0603', PkgStyle) = 0) And (Pos('0805', PkgStyle) = 0) And
           (Pos('1206', PkgStyle) = 0) And (Pos('1210', PkgStyle) = 0) And
           (Pos('2010', PkgStyle) = 0) And (Pos('2512', PkgStyle) = 0) Then
        Begin
            Result := True;
        End;
    End;
End;

{..............................................................................}
{ Parse the ignore list string into a list of numeric values                   }
{..............................................................................}
Function ParseIgnoreList(IgnoreStr : String) : TStringList;
Var
    StartPos, CommaPos : Integer;
    Token              : String;
Begin
    Result := TStringList.Create;
    If IgnoreStr = '' Then Exit;

    StartPos := 1;
    While StartPos <= Length(IgnoreStr) Do
    Begin
        CommaPos := StartPos;
        While (CommaPos <= Length(IgnoreStr)) And (Copy(IgnoreStr, CommaPos, 1) <> ',') Do
            Inc(CommaPos);

        Token := Trim(Copy(IgnoreStr, StartPos, CommaPos - StartPos));
        If Token <> '' Then
            Result.Add(Token);

        StartPos := CommaPos + 1;
    End;
End;

{..............................................................................}
{ Check if a resistance value is in the ignore list                            }
{..............................................................................}
Function IsInIgnoreList(Value : Double; IgnoreList : TStringList) : Boolean;
Var
    I        : Integer;
    IgnoreVal: Double;
Begin
    Result := False;
    For I := 0 To IgnoreList.Count - 1 Do
    Begin
        // Parse the same way as component values so "4.7k", "1M", "220R"
        // all work; plain StrToFloatDef returned -1 for any suffixed entry
        // and the entry was silently never ignored
        IgnoreVal := ParseResistanceValue(IgnoreList.Strings[I]);
        If (IgnoreVal >= 0) And (Abs(Value - IgnoreVal) <= 0.001 * IgnoreVal + 0.01) Then
        Begin
            Result := True;
            Exit;
        End;
    End;
End;

{..............................................................................}
{ Collect unique resistor (ohms) or capacitor (pF) values from all schematic   }
{ sheets using user-selected parameter names for description, value, and       }
{ package.                                                                     }
{..............................................................................}
Function CollectSchematicValues(Capacitors : Boolean;
                                DescParamName, DescPrefix, ValueParamName, PkgParamName, TolParamName : String;
                                AllowedPkgs : TStringList; AllowOther : Boolean;
                                IgnoreList : TStringList; MaxTolPct : Double) : TStringList;
Var
    I             : Integer;
    Project       : IProject;
    Doc           : IDocument;
    SchDoc        : ISch_Document;
    Iterator      : ISch_Iterator;
    AComponent    : ISch_Component;
    DescStr       : String;
    ValueStr      : String;
    PkgStr        : String;
    TolStr        : String;
    TolPct        : Double;
    ResValue      : Double;
    ResStr        : String;
    Found         : Boolean;
    J             : Integer;
    PrefixLen     : Integer;
    UpperPrefix   : String;
Begin
    Result := TStringList.Create;

    Project := GetWorkspace.DM_FocusedProject;
    If Project = Nil Then
    Begin
        ShowMessage('No project is currently open.');
        Exit;
    End;

    UpperPrefix := UpperCase(DescPrefix);
    PrefixLen := Length(UpperPrefix);

    Project.DM_Compile;

    For I := 0 To Project.DM_LogicalDocumentCount - 1 Do
    Begin
        Doc := Project.DM_LogicalDocuments(I);
        If Doc.DM_DocumentKind = 'SCH' Then
        Begin
            Client.OpenDocument('SCH', Doc.DM_FullPath);
            SchDoc := SchServer.GetSchDocumentByPath(Doc.DM_FullPath);

            If SchDoc <> Nil Then
            Begin
                Iterator := SchDoc.SchIterator_Create;
                Iterator.AddFilter_ObjectSet(MkSet(eSchComponent));
                Try
                    AComponent := Iterator.FirstSchObject;
                    While AComponent <> Nil Do
                    Begin
                        // Check if component matches the ID filter
                        DescStr := UpperCase(GetParameterValue(AComponent, DescParamName));

                        If Copy(DescStr, 1, PrefixLen) = UpperPrefix Then
                        Begin
                            // Get package and value using user-selected parameter names
                            PkgStr := GetParameterValue(AComponent, PkgParamName);
                            ValueStr := GetParameterValue(AComponent, ValueParamName);

                            // Check package filter
                            If PackageMatchesFilter(PkgStr, AllowedPkgs, AllowOther) Then
                            Begin
                                // Tolerance filter: empty value passes (lenient for sparse BOMs);
                                // non-empty value must parse and be <= threshold.
                                TolStr := Trim(GetParameterValue(AComponent, TolParamName));
                                TolPct := -1;
                                If TolStr <> '' Then
                                    TolPct := ParseTolerancePercent(TolStr);

                                If (TolStr = '') Or
                                   ((TolPct >= 0) And (TolPct <= MaxTolPct)) Then
                                Begin
                                    If Capacitors Then
                                        ResValue := ParseCapacitancePF(ValueStr)
                                    Else
                                        ResValue := ParseResistanceValue(ValueStr);

                                    If (ResValue >= 0) And (Not IsInIgnoreList(ResValue, IgnoreList)) Then
                                    Begin
                                        // Add only unique values
                                        ResStr := FormatFloat('0.##', ResValue);
                                        Found := False;
                                        For J := 0 To Result.Count - 1 Do
                                        Begin
                                            If Result.Strings[J] = ResStr Then
                                            Begin
                                                Found := True;
                                                Break;
                                            End;
                                        End;
                                        If Not Found Then
                                            Result.Add(ResStr);
                                    End;
                                End;
                            End;
                        End;

                        AComponent := Iterator.NextSchObject;
                    End;
                Finally
                    SchDoc.SchIterator_Destroy(Iterator);
                End;
            End;
        End;
    End;
End;

{..............................................................................}
{ Generate standard E-series resistor values                                   }
{..............................................................................}
Function GenerateStandardValues(ToleranceIndex : Integer; ResMin, ResMax : Double;
                                 IgnoreList : TStringList) : TStringList;
Var
    N, SigFigs   : Integer;
    Decade       : Double;
    DecadeIdx    : Integer;
    I            : Integer;
    ResValue     : Double;
    ResStr       : String;
Begin
    Result := TStringList.Create;

    If ToleranceIndex = 1 Then
    Begin
        N := 48;  SigFigs := 3;
    End
    Else If ToleranceIndex = 2 Then
    Begin
        N := 24;  SigFigs := 2;
    End
    Else If ToleranceIndex = 3 Then
    Begin
        N := 12;  SigFigs := 2;
    End
    Else If ToleranceIndex = 4 Then
    Begin
        N := 192; SigFigs := 3;
    End
    Else
    Begin
        N := 96;  SigFigs := 3;
    End;

    For DecadeIdx := 1 To 7 Do
    Begin
        Decade := Power(10, DecadeIdx);
        For I := 0 To N - 1 Do
        Begin
            ResValue := RoundToSigFigs(Decade * Power(10, I / N), SigFigs);

            If ResValue > ResMax Then Break;
            If ResValue < ResMin Then Continue;

            If Not IsInIgnoreList(ResValue, IgnoreList) Then
            Begin
                ResStr := FormatFloat('0.##', ResValue);
                Result.Add(ResStr);
            End;
        End;
    End;
End;

{..............................................................................}
{ Populate the results grid with voltage divider calculations. R1 (and R1b)   }
{ are drawn from R1Values, R2 (and R2b) from R2Values, so each side can use    }
{ its own source. AtLeastVtop drops results whose Vtop is below the target.    }
{ Returns False if nothing was found.                                          }
{..............................................................................}
Function CalculateAndDisplay(R1Values, R2Values : TStringList;
                              Vin, Vout, R1Min, R1Max, R2Min, R2Max, MinCurrent, MaxCurrent : Double;
                              TwoR1, TwoR2, AtLeastVtop : Boolean; MaxResults : Integer) : Boolean;
Var
    I, J, K, L, M  : Integer;
    R1, R2         : Double;
    R1b, R2b       : Double;
    Res1, Res2     : Double;
    ApproxVin      : Double;
    ApproxVout     : Double;
    DeltaVin       : Double;
    DeltaVout      : Double;
    Current        : Double;
    VoutPct        : Double;
    R1Count        : Integer;
    R2Count        : Integer;
    ResultCount    : Integer;
    Grid           : TStringGrid;
    InsertPos      : Integer;
Begin
    Result := False;
    Grid := FormResults.StringGridResults;
    R1Count := R1Values.Count;
    R2Count := R2Values.Count;
    ResultCount := 0;

    BeginHourGlass;
    Try
        For I := 0 To R1Count - 1 Do
        Begin
            R1 := StrToFloatDef(R1Values.Strings[I], -1);
            If R1 < 0 Then Continue;

            For K := -1 To R1Count - 1 Do
            Begin
                If Not TwoR1 Then
                Begin
                    If K > -1 Then Break;
                    R1b := 0;
                End
                Else
                Begin
                    If K = -1 Then
                        R1b := 0
                    Else
                    Begin
                        R1b := StrToFloatDef(R1Values.Strings[K], -1);
                        If R1b < 0 Then Continue;
                    End;
                End;

                Res1 := R1 + R1b;
                If (Res1 < R1Min) Or (Res1 > R1Max) Then Continue;

                For J := 0 To R2Count - 1 Do
                Begin
                    R2 := StrToFloatDef(R2Values.Strings[J], -1);
                    If R2 < 0 Then Continue;

                    For L := -1 To R2Count - 1 Do
                    Begin
                        If Not TwoR2 Then
                        Begin
                            If L > -1 Then Break;
                            R2b := 0;
                        End
                        Else
                        Begin
                            If L = -1 Then
                                R2b := 0
                            Else
                            Begin
                                R2b := StrToFloatDef(R2Values.Strings[L], -1);
                                If R2b < 0 Then Continue;
                            End;
                        End;

                        Res2 := R2 + R2b;
                        If (Res2 < R2Min) Or (Res2 > R2Max) Then Continue;
                        If (Res1 + Res2) = 0 Then Continue;

                        ApproxVin := Vout * ((Res1 + Res2) / Res2);
                        // Small allowance so an exact ratio isn't lost to rounding
                        If AtLeastVtop And (ApproxVin < Vin * (1 - 1e-9)) Then Continue;
                        ApproxVout := Vin * (Res2 / (Res1 + Res2));
                        DeltaVin := Abs(ApproxVin - Vin);
                        DeltaVout := Abs(ApproxVout - Vout);
                        Current := Vin / (Res1 + Res2);

                        If (Current > MaxCurrent) Or (Current < MinCurrent) Then Continue;

                        If Vout <> 0 Then
                            VoutPct := (DeltaVout / Vout) * 100
                        Else
                            VoutPct := 0;

                        If (ResultCount < MaxResults) Or (DeltaVout < ArrDeltaVout[ResultCount - 1]) Then
                        Begin
                            InsertPos := ResultCount;
                            While (InsertPos > 0) And (DeltaVout < ArrDeltaVout[InsertPos - 1]) Do
                                Dec(InsertPos);

                            If ResultCount < MaxResults Then
                                Inc(ResultCount)
                            Else If InsertPos >= MaxResults Then
                                Continue;

                            // M, not K: K is the R1b loop counter and must survive this
                            If InsertPos < ResultCount - 1 Then
                            Begin
                                For M := ResultCount - 1 DownTo InsertPos + 1 Do
                                Begin
                                    ArrDeltaVin[M]  := ArrDeltaVin[M - 1];
                                    ArrDeltaVout[M] := ArrDeltaVout[M - 1];
                                    ArrVin[M]       := ArrVin[M - 1];
                                    ArrVout[M]      := ArrVout[M - 1];
                                    ArrR1[M]        := ArrR1[M - 1];
                                    ArrR1b[M]       := ArrR1b[M - 1];
                                    ArrR2[M]        := ArrR2[M - 1];
                                    ArrR2b[M]       := ArrR2b[M - 1];
                                    ArrCurrent[M]   := ArrCurrent[M - 1];
                                    ArrVoutPct[M]   := ArrVoutPct[M - 1];
                                    ArrRatio[M]     := ArrRatio[M - 1];
                                End;
                            End;

                            ArrDeltaVin[InsertPos]  := DeltaVin;
                            ArrDeltaVout[InsertPos] := DeltaVout;
                            ArrVin[InsertPos]       := ApproxVin;
                            ArrVout[InsertPos]      := ApproxVout;
                            ArrR1[InsertPos]        := R1;
                            ArrR1b[InsertPos]       := R1b;
                            ArrR2[InsertPos]        := R2;
                            ArrR2b[InsertPos]       := R2b;
                            ArrCurrent[InsertPos]   := Current;
                            ArrVoutPct[InsertPos]   := VoutPct;
                            If Res2 <> 0 Then
                                ArrRatio[InsertPos] := Res1 / Res2
                            Else
                                ArrRatio[InsertPos] := 0;
                        End;
                    End;
                End;
            End;
        End;
    Finally
        EndHourGlass;
    End;

    If ResultCount = 0 Then
    Begin
        ShowMessage('No valid voltage divider combinations found.' + #13 +
                   'Try adjusting the R1/R2 range, resistor sources or current limit.');
        Exit;
    End;

    Grid.ColCount := 11;
    Grid.RowCount := ResultCount + 1;
    // No local array for the headers: see the note on the working arrays
    Grid.Cells[0, 0]  := 'Delta Vtop';
    Grid.Cells[1, 0]  := 'Delta Vdiv';
    Grid.Cells[2, 0]  := 'Vtop (V)';
    Grid.Cells[3, 0]  := 'Vdivider (V)';
    Grid.Cells[4, 0]  := 'Error %';
    Grid.Cells[5, 0]  := 'R1';
    Grid.Cells[6, 0]  := 'R1b';
    Grid.Cells[7, 0]  := 'R2';
    Grid.Cells[8, 0]  := 'R2b';
    Grid.Cells[9, 0]  := 'Current (mA)';
    Grid.Cells[10, 0] := 'R1/R2 Ratio';

    For I := 0 To ResultCount - 1 Do
    Begin
        Grid.Cells[0, I + 1]  := FormatFloat('0.000000', ArrDeltaVin[I]);
        Grid.Cells[1, I + 1]  := FormatFloat('0.000000', ArrDeltaVout[I]);
        Grid.Cells[2, I + 1]  := FormatFloat('0.0000', ArrVin[I]);
        Grid.Cells[3, I + 1]  := FormatFloat('0.0000', ArrVout[I]);
        Grid.Cells[4, I + 1]  := FormatFloat('0.000', ArrVoutPct[I]);
        Grid.Cells[5, I + 1]  := FormatResistance(ArrR1[I]);
        Grid.Cells[6, I + 1]  := FormatResistance(ArrR1b[I]);
        Grid.Cells[7, I + 1]  := FormatResistance(ArrR2[I]);
        Grid.Cells[8, I + 1]  := FormatResistance(ArrR2b[I]);
        Grid.Cells[9, I + 1]  := FormatFloat('0.000', ArrCurrent[I] * 1000);
        Grid.Cells[10, I + 1] := FormatFloat('0.000', ArrRatio[I]);
    End;

    Grid.ColWidths[0]  := 80;
    Grid.ColWidths[1]  := 80;
    Grid.ColWidths[2]  := 70;
    Grid.ColWidths[3]  := 70;
    Grid.ColWidths[4]  := 60;
    Grid.ColWidths[5]  := 75;
    Grid.ColWidths[6]  := 75;
    Grid.ColWidths[7]  := 75;
    Grid.ColWidths[8]  := 75;
    Grid.ColWidths[9]  := 85;
    Grid.ColWidths[10] := 80;

    FormResults.ComboBoxFilterColumn.Clear;
    FormResults.ComboBoxFilterColumn.Items.Add('All Columns');
    For I := 0 To 10 Do
        FormResults.ComboBoxFilterColumn.Items.Add(Grid.Cells[I, 0]);
    FormResults.ComboBoxFilterColumn.ItemIndex := 0;

    AllDataRowCount := 0;
    FormResults.EditFilter.Text := '';
    FormResults.LabelCount.Caption := 'Results: ' + IntToStr(ResultCount);
    FormResults.Caption := 'Voltage Divider Results';
    Result := True;
End;

{..............................................................................}
{ One candidate for the Resistor Sum results, encoded so a plain (lexical)     }
{ TStringList sort orders by absolute deviation: the key is the deviation      }
{ zero-padded to a fixed width, followed by the fields.                        }
{..............................................................................}
Function SumCandidate(Total, Target, R1, R2, R3 : Double; Parts : Integer; Kind : String) : String;
Var
    Dev : Double;
Begin
    Dev := Total - Target;
    Result := FormatFloat('0000000000.000000', Abs(Dev)) + ';' + FloatToStr(Total) + ';' +
              FloatToStr(Dev) + ';' + FloatToStr(R1) + ';' + FloatToStr(R2) + ';' +
              FloatToStr(R3) + ';' + IntToStr(Parts) + ';' + Kind;
End;

{..............................................................................}
{ Resistance of resistors in parallel (any argument of 0 is "not present")     }
{..............................................................................}
Function Parallel3(A, B, C : Double) : Double;
Var
    Sum : Double;
Begin
    Sum := 0;
    If A > 0 Then Sum := Sum + 1 / A;
    If B > 0 Then Sum := Sum + 1 / B;
    If C > 0 Then Sum := Sum + 1 / C;
    If Sum > 0 Then Result := 1 / Sum
    Else Result := 0;
End;

{..............................................................................}
{ Resistor Sum tab: every combination of two or three resistors, in series    }
{ and/or in parallel, whose total is within MaxDevPct of Target, sorted by    }
{ deviation. The values are sorted ascending and a binary search jumps        }
{ straight to the part of each loop that can land inside the window (for      }
{ parallel, the total rises as the larger resistor grows, so the same trick   }
{ works with the reciprocal), so even E192 triples stay quick.                }
{ Fills the results grid; returns False if nothing was found.                  }
{..............................................................................}
Function CalculateAndDisplaySum(ResistorValues : TStringList; Target, MaxDevPct : Double;
                                Use2, Use3, UseSeries, UseParallel : Boolean; MaxResults : Integer) : Boolean;
Var
    N, I, J, K     : Integer;
    Lo, Hi, Mid    : Integer;
    V, Need, Rem   : Double;
    Limit, Low     : Double;
    Total          : Double;
    Cands, Item    : TStringList;
    ResultCount    : Integer;
    Grid           : TStringGrid;
    Dev            : Double;
Begin
    Result := False;
    Grid := FormResults.StringGridResults;

    // Numeric, ascending copy of the values (insertion sort; lists are small)
    N := 0;
    For I := 0 To ResistorValues.Count - 1 Do
    Begin
        V := StrToFloatDef(ResistorValues.Strings[I], -1);
        If (V <= 0) Or (N >= 10000) Then Continue;
        J := N;
        While (J > 0) And (Vals[J - 1] > V) Do
        Begin
            Vals[J] := Vals[J - 1];
            Dec(J);
        End;
        Vals[J] := V;
        Inc(N);
    End;

    Limit := Target * (1 + MaxDevPct / 100);
    Low   := Target * (1 - MaxDevPct / 100);
    Cands := TStringList.Create;

    BeginHourGlass;
    Try
        // ---------------- Series: total = a + b (+ c), rises with each value
        If UseSeries Then
        For I := 0 To N - 1 Do
        Begin
            If Vals[I] > Limit Then Break;

            If Use2 Then
            Begin
                // First J >= I whose value can reach the window with Vals[I]
                Need := Low - Vals[I];
                Lo := I; Hi := N;
                While Lo < Hi Do
                Begin
                    Mid := (Lo + Hi) Div 2;
                    If Vals[Mid] < Need Then Lo := Mid + 1 Else Hi := Mid;
                End;
                J := Lo;
                While J < N Do
                Begin
                    Total := Vals[I] + Vals[J];
                    If Total > Limit Then Break;
                    If Total >= Low Then Cands.Add(SumCandidate(Total, Target, Vals[I], Vals[J], 0, 2, 'Series'));
                    Inc(J);
                End;
            End;

            If Use3 Then
            Begin
                For J := I To N - 1 Do
                Begin
                    If Vals[I] + Vals[J] > Limit Then Break;
                    // First K >= J whose value completes the sum into the window
                    Need := Low - Vals[I] - Vals[J];
                    Lo := J; Hi := N;
                    While Lo < Hi Do
                    Begin
                        Mid := (Lo + Hi) Div 2;
                        If Vals[Mid] < Need Then Lo := Mid + 1 Else Hi := Mid;
                    End;
                    K := Lo;
                    While K < N Do
                    Begin
                        Total := Vals[I] + Vals[J] + Vals[K];
                        If Total > Limit Then Break;
                        If Total >= Low Then Cands.Add(SumCandidate(Total, Target, Vals[I], Vals[J], Vals[K], 3, 'Series'));
                        Inc(K);
                    End;
                End;
            End;
        End;

        // ---------------- Parallel: 1/total = 1/a + 1/b (+ 1/c). With a <= b <= c
        // the total lies below a and rises as the larger value grows, so each
        // value must exceed Low and the search jumps to the reciprocal need.
        If UseParallel Then
        For I := 0 To N - 1 Do
        Begin
            If Vals[I] <= Low Then Continue;      // total is always below Vals[I]

            If Use2 Then
            Begin
                // Smallest J >= I that lifts the total to Low: 1/b <= 1/Low - 1/a
                Rem := 1 / Low - 1 / Vals[I];
                If Rem > 0 Then
                Begin
                    Need := 1 / Rem;
                    Lo := I; Hi := N;
                    While Lo < Hi Do
                    Begin
                        Mid := (Lo + Hi) Div 2;
                        If Vals[Mid] < Need Then Lo := Mid + 1 Else Hi := Mid;
                    End;
                    J := Lo;
                    While J < N Do
                    Begin
                        Total := Parallel3(Vals[I], Vals[J], 0);
                        If Total > Limit Then Break;
                        If Total >= Low Then Cands.Add(SumCandidate(Total, Target, Vals[I], Vals[J], 0, 2, 'Parallel'));
                        Inc(J);
                    End;
                End;
            End;

            If Use3 Then
            Begin
                For J := I To N - 1 Do
                Begin
                    // Need 1/c <= 1/Low - 1/a - 1/b; as b grows this only gets easier
                    Rem := 1 / Low - 1 / Vals[I] - 1 / Vals[J];
                    If Rem <= 0 Then Continue;
                    Need := 1 / Rem;
                    Lo := J; Hi := N;
                    While Lo < Hi Do
                    Begin
                        Mid := (Lo + Hi) Div 2;
                        If Vals[Mid] < Need Then Lo := Mid + 1 Else Hi := Mid;
                    End;
                    K := Lo;
                    While K < N Do
                    Begin
                        Total := Parallel3(Vals[I], Vals[J], Vals[K]);
                        If Total > Limit Then Break;
                        If Total >= Low Then Cands.Add(SumCandidate(Total, Target, Vals[I], Vals[J], Vals[K], 3, 'Parallel'));
                        Inc(K);
                    End;
                    // Once a || b alone is already above Limit, larger b cannot help
                    If Parallel3(Vals[I], Vals[J], 0) > Limit Then Break;
                End;
            End;
        End;
    Finally
        EndHourGlass;
    End;

    If Cands.Count = 0 Then
    Begin
        ShowMessage('No combinations found within ' + FloatToStr(MaxDevPct) + '% of ' +
                    FormatResistance(Target) + '.' + #13 +
                    'Try a larger deviation, three resistors, parallel as well as series, or a different source.');
        Cands.Free;
        Exit;
    End;

    Cands.Sort;   // by absolute deviation (see SumCandidate)
    ResultCount := Cands.Count;
    If ResultCount > MaxResults Then ResultCount := MaxResults;

    Grid.ColCount := 8;
    Grid.RowCount := ResultCount + 1;
    // No local array for the headers: see the note on the working arrays
    Grid.Cells[0, 0] := 'Total';
    Grid.Cells[1, 0] := 'Deviation (ohms)';
    Grid.Cells[2, 0] := 'Deviation %';
    Grid.Cells[3, 0] := 'Type';
    Grid.Cells[4, 0] := 'R1';
    Grid.Cells[5, 0] := 'R2';
    Grid.Cells[6, 0] := 'R3';
    Grid.Cells[7, 0] := 'Parts';

    Item := TStringList.Create;
    Item.Delimiter := ';';
    Item.StrictDelimiter := True;
    For I := 0 To ResultCount - 1 Do
    Begin
        Item.DelimitedText := Cands.Strings[I];
        Total := StrToFloatDef(Item.Strings[1], 0);
        Dev   := StrToFloatDef(Item.Strings[2], 0);
        Grid.Cells[0, I + 1] := FormatFloat('0.###', Total);
        Grid.Cells[1, I + 1] := FormatFloat('0.###', Dev);
        If Target <> 0 Then
            Grid.Cells[2, I + 1] := FormatFloat('0.0000', Dev / Target * 100)
        Else
            Grid.Cells[2, I + 1] := '';
        Grid.Cells[3, I + 1] := Item.Strings[7];
        Grid.Cells[4, I + 1] := FormatResistance(StrToFloatDef(Item.Strings[3], 0));
        Grid.Cells[5, I + 1] := FormatResistance(StrToFloatDef(Item.Strings[4], 0));
        If StrToFloatDef(Item.Strings[5], 0) > 0 Then
            Grid.Cells[6, I + 1] := FormatResistance(StrToFloatDef(Item.Strings[5], 0))
        Else
            Grid.Cells[6, I + 1] := '';
        Grid.Cells[7, I + 1] := Item.Strings[6];
    End;
    Item.Free;

    Grid.ColWidths[0] := 90;
    Grid.ColWidths[1] := 110;
    Grid.ColWidths[2] := 85;
    Grid.ColWidths[3] := 65;
    Grid.ColWidths[4] := 75;
    Grid.ColWidths[5] := 75;
    Grid.ColWidths[6] := 75;
    Grid.ColWidths[7] := 50;

    FormResults.ComboBoxFilterColumn.Clear;
    FormResults.ComboBoxFilterColumn.Items.Add('All Columns');
    For I := 0 To 7 Do
        FormResults.ComboBoxFilterColumn.Items.Add(Grid.Cells[I, 0]);
    FormResults.ComboBoxFilterColumn.ItemIndex := 0;

    AllDataRowCount := 0;
    FormResults.EditFilter.Text := '';
    FormResults.LabelCount.Caption := 'Results: ' + IntToStr(ResultCount) +
                                      ' (of ' + IntToStr(Cands.Count) + ' within ' + FloatToStr(MaxDevPct) + '%)';
    FormResults.Caption := 'Resistor Sum Results - target ' + FormatResistance(Target);
    Cands.Free;
    Result := True;
End;

{..............................................................................}
{ Resistor Sum tab flow: read the tab's inputs, gather values from the chosen  }
{ source with the shared filters, search and show the results.                 }
{ Returns True when the results were closed (done), False to return to the     }
{ main form (Back, or an input problem).                                       }
{..............................................................................}
Function RunSumMode(DescParamName, DescPrefix, ValueParamName, PkgParamName, TolParamName : String;
                    MaxTolPct : Double; UseSchematic : Boolean; ToleranceIdx, MaxResults : Integer) : Boolean;
Var
    Target, MaxDevPct   : Double;
    Use2, Use3          : Boolean;
    UseSeries           : Boolean;
    UseParallel         : Boolean;
    IgnoreList          : TStringList;
    ResistorValues      : TStringList;
    AllowedPkgs         : TStringList;
    ModalResult         : Integer;
Begin
    Result := False;

    Target := ParseResistanceValue(FormMain.EditSumTarget.Text);
    If Target <= 0 Then
    Begin
        ShowMessage('Enter a valid target resistance, e.g. 21.5k, 4.7M or 330.');
        Exit;
    End;
    MaxDevPct := StrToFloatDef(FormMain.EditSumMaxDev.Text, 1);
    If MaxDevPct <= 0 Then MaxDevPct := 1;

    Use2 := FormMain.CheckBoxSum2.Checked;
    Use3 := FormMain.CheckBoxSum3.Checked;
    UseSeries := FormMain.CheckBoxSumSeries.Checked;
    UseParallel := FormMain.CheckBoxSumParallel.Checked;
    If Not (Use2 Or Use3) Then
    Begin
        ShowMessage('Select two resistors, three resistors, or both.');
        Exit;
    End;
    If Not (UseSeries Or UseParallel) Then
    Begin
        ShowMessage('Select series, parallel, or both.');
        Exit;
    End;

    If MaxResults < 1 Then MaxResults := 100;
    If MaxResults > 10000 Then MaxResults := 10000;

    IgnoreList := ParseIgnoreList(FormMain.EditIgnoreList.Text);

    If UseSchematic Then
    Begin
        AllowedPkgs := BuildPackageFilter;
        ResistorValues := CollectSchematicValues(False,
            DescParamName, DescPrefix, ValueParamName, PkgParamName, TolParamName,
            AllowedPkgs, FormMain.CheckBoxOther.Checked, IgnoreList, MaxTolPct);
        AllowedPkgs.Free;

        If ResistorValues.Count = 0 Then
        Begin
            ShowMessage('No resistors found in schematic.' + #13 +
                       'Check parameter mapping and package selections.');
            ResistorValues.Free;
            IgnoreList.Free;
            Exit;
        End;
    End
    Else
    Begin
        // Series needs values up to the top of the window; parallel needs
        // values above it (up to about 100x the target is worth having)
        If UseParallel Then
            ResistorValues := GenerateStandardValues(ToleranceIdx, 1, Target * 100, IgnoreList)
        Else
            ResistorValues := GenerateStandardValues(ToleranceIdx, 1, Target * (1 + MaxDevPct / 100), IgnoreList);
    End;

    If CalculateAndDisplaySum(ResistorValues, Target, MaxDevPct, Use2, Use3, UseSeries, UseParallel, MaxResults) Then
    Begin
        ModalResult := FormResults.ShowModal;
        If ModalResult <> mrAbort Then Result := True;   // Back returns to the form
    End;

    ResistorValues.Free;
    IgnoreList.Free;
End;

{..............................................................................}
{ RC Filter tab: every resistor/capacitor pair inside the given ranges, sorted }
{ by how close its rise time is to Target (seconds). An RC low-pass driven by   }
{ a step goes from LowPct to HighPct of its final value in                      }
{   R * C * ln((100 - LowPct) / (100 - HighPct)),  2.197 * RC for 10% to 90%.   }
{ Fills the results grid; returns False if there were no pairs.                }
{..............................................................................}
Function CalculateAndDisplayRC(ResistorValues, CapacitorValues : TStringList;
                               Target, LowPct, HighPct, RMin, RMax, CMinPF, CMaxPF : Double;
                               MaxResults : Integer) : Boolean;
Var
    I, J         : Integer;
    R, CapPF     : Double;
    Tau, Factor  : Double;
    ErrPct       : Double;
    UnitName     : String;
    UnitScale    : Double;
    Cands, Item  : TStringList;
    ResultCount  : Integer;
    Grid         : TStringGrid;
Begin
    Result := False;
    Grid := FormResults.StringGridResults;
    Factor := Ln((100 - LowPct) / (100 - HighPct));

    // The key is the error zero-padded to a fixed width, so a plain sort
    // puts the closest pair first (as in SumCandidate)
    Cands := TStringList.Create;
    BeginHourGlass;
    Try
        For I := 0 To ResistorValues.Count - 1 Do
        Begin
            R := StrToFloatDef(ResistorValues.Strings[I], -1);
            If (R <= 0) Or (R < RMin) Or (R > RMax) Then Continue;

            For J := 0 To CapacitorValues.Count - 1 Do
            Begin
                CapPF := StrToFloatDef(CapacitorValues.Strings[J], -1);
                // The margin keeps a limit typed as 0.1uF from missing 0.1uF by rounding
                If (CapPF <= 0) Or (CapPF < CMinPF * 0.9999) Or (CapPF > CMaxPF * 1.0001) Then Continue;

                Tau := R * CapPF / 1000000000000;
                ErrPct := Abs(Tau * Factor - Target) / Target * 100;
                Cands.Add(FormatFloat('000000000000000.000000', ErrPct) + ';' +
                          FloatToStr(R) + ';' + FloatToStr(CapPF));
            End;
        End;
        Cands.Sort;
    Finally
        EndHourGlass;
    End;

    If Cands.Count = 0 Then
    Begin
        ShowMessage('No resistor and capacitor pairs are inside the R and C limits.' + #13 +
                    'The source has ' + IntToStr(ResistorValues.Count) + ' resistor and ' +
                    IntToStr(CapacitorValues.Count) + ' capacitor values. Try wider limits.');
        Cands.Free;
        Exit;
    End;

    ResultCount := Cands.Count;
    If ResultCount > MaxResults Then ResultCount := MaxResults;

    // Times are shown in one unit, picked from the target, so the column sorts
    If Target < 0.000001 Then
    Begin
        UnitName := 'ns';  UnitScale := 1000000000;
    End
    Else If Target < 0.001 Then
    Begin
        UnitName := 'us';  UnitScale := 1000000;
    End
    Else If Target < 1 Then
    Begin
        UnitName := 'ms';  UnitScale := 1000;
    End
    Else
    Begin
        UnitName := 's';   UnitScale := 1;
    End;

    Grid.ColCount := 6;
    Grid.RowCount := ResultCount + 1;
    // No local array for the headers: see the note on the working arrays
    Grid.Cells[0, 0] := 'Error %';
    Grid.Cells[1, 0] := 'Rise time (' + UnitName + ')';
    Grid.Cells[2, 0] := 'R';
    Grid.Cells[3, 0] := 'C';
    Grid.Cells[4, 0] := 'RC (' + UnitName + ')';
    Grid.Cells[5, 0] := 'Cutoff (Hz)';

    Item := TStringList.Create;
    Item.Delimiter := ';';
    Item.StrictDelimiter := True;
    For I := 0 To ResultCount - 1 Do
    Begin
        Item.DelimitedText := Cands.Strings[I];
        R     := StrToFloatDef(Item.Strings[1], 0);
        CapPF := StrToFloatDef(Item.Strings[2], 0);
        Tau   := R * CapPF / 1000000000000;
        Grid.Cells[0, I + 1] := FormatFloat('0.00', StrToFloatDef(Item.Strings[0], 0));
        Grid.Cells[1, I + 1] := FormatFloat('0.####', Tau * Factor * UnitScale);
        Grid.Cells[2, I + 1] := FormatResistance(R);
        Grid.Cells[3, I + 1] := FormatCapacitance(CapPF);
        Grid.Cells[4, I + 1] := FormatFloat('0.####', Tau * UnitScale);
        Grid.Cells[5, I + 1] := FormatFloat('0.###', 1 / (2 * Pi * Tau));
    End;
    Item.Free;

    Grid.ColWidths[0] := 80;
    Grid.ColWidths[1] := 110;
    Grid.ColWidths[2] := 80;
    Grid.ColWidths[3] := 80;
    Grid.ColWidths[4] := 100;
    Grid.ColWidths[5] := 110;

    FormResults.ComboBoxFilterColumn.Clear;
    FormResults.ComboBoxFilterColumn.Items.Add('All Columns');
    For I := 0 To 5 Do
        FormResults.ComboBoxFilterColumn.Items.Add(Grid.Cells[I, 0]);
    FormResults.ComboBoxFilterColumn.ItemIndex := 0;

    AllDataRowCount := 0;
    LastColumnCount := 0;     // the headers change with the unit, so sorting must re-read them
    FormResults.EditFilter.Text := '';
    FormResults.LabelCount.Caption := 'Results: ' + IntToStr(ResultCount) + ' of ' + IntToStr(Cands.Count);
    FormResults.Caption := 'RC Filter Results - target ' + FormMain.EditRCTarget.Text + ', ' +
                           FloatToStr(LowPct) + '% to ' + FloatToStr(HighPct) + '%';
    Cands.Free;
    Result := True;
End;

{..............................................................................}
{ RC Filter tab flow: read the tab's inputs, gather capacitors from the        }
{ schematic and resistors from the chosen source, search and show the results. }
{ Returns True when the results were closed (done), False to return to the     }
{ main form (Back, or an input problem).                                       }
{..............................................................................}
Function RunRCMode(DescParamName, DescPrefix, ValueParamName, PkgParamName, TolParamName : String;
                   MaxTolPct : Double; UseSchematic : Boolean; ToleranceIdx, MaxResults : Integer) : Boolean;
Var
    Target            : Double;
    LowPct, HighPct   : Double;
    RMin, RMax        : Double;
    CMinPF, CMaxPF    : Double;
    CapTolPct         : Double;
    NoIgnore          : TStringList;
    IgnoreList        : TStringList;
    AllowedPkgs       : TStringList;
    ResistorValues    : TStringList;
    CapacitorValues   : TStringList;
    ModalResult       : Integer;
Begin
    Result := False;

    Target := ParseEngValue(FormMain.EditRCTarget.Text, 'S');
    If Target <= 0 Then
    Begin
        ShowMessage('Enter a target rise time with its unit, e.g. 200ns, 10us or 1.5ms.');
        Exit;
    End;

    LowPct  := StrToFloatDef(FormMain.EditRCLowPct.Text, -1);
    HighPct := StrToFloatDef(FormMain.EditRCHighPct.Text, -1);
    If (LowPct < 0) Or (HighPct <= LowPct) Or (HighPct >= 100) Then
    Begin
        ShowMessage('The rise time percentages must run upwards from 0 or more to less than 100, e.g. 10 to 90.');
        Exit;
    End;

    RMin := ParseResistanceValue(FormMain.EditRCResMin.Text);
    RMax := ParseResistanceValue(FormMain.EditRCResMax.Text);
    If (RMin < 0) Or (RMax < RMin) Then
    Begin
        ShowMessage('Enter valid resistor limits, e.g. 100 to 100k.');
        Exit;
    End;

    CMinPF := ParseCapacitancePF(FormMain.EditRCCapMin.Text);
    CMaxPF := ParseCapacitancePF(FormMain.EditRCCapMax.Text);
    If (CMinPF < 0) Or (CMaxPF < CMinPF) Then
    Begin
        ShowMessage('Enter valid capacitor limits with their units, e.g. 10pF to 10uF.');
        Exit;
    End;

    CapTolPct := StrToFloatDef(FormMain.EditRCCapTol.Text, -1);
    If CapTolPct <= 0 Then
    Begin
        ShowMessage('Enter a valid maximum capacitor tolerance, e.g. 20.');
        Exit;
    End;

    If MaxResults < 1 Then MaxResults := 100;
    If MaxResults > 10000 Then MaxResults := 10000;

    IgnoreList  := ParseIgnoreList(FormMain.EditIgnoreList.Text);
    NoIgnore    := TStringList.Create;      // the ignore list holds ohms, not capacitances
    AllowedPkgs := BuildPackageFilter;

    CapacitorValues := CollectSchematicValues(True,
        DescParamName, FormMain.EditRCCapPrefix.Text, ValueParamName, PkgParamName, TolParamName,
        AllowedPkgs, FormMain.CheckBoxOther.Checked, NoIgnore, CapTolPct);

    If UseSchematic Then
        ResistorValues := CollectSchematicValues(False,
            DescParamName, DescPrefix, ValueParamName, PkgParamName, TolParamName,
            AllowedPkgs, FormMain.CheckBoxOther.Checked, IgnoreList, MaxTolPct)
    Else
        // The margin keeps a limit that is itself a standard value from being lost to rounding
        ResistorValues := GenerateStandardValues(ToleranceIdx, RMin * 0.9999, RMax * 1.0001, IgnoreList);

    If CapacitorValues.Count = 0 Then
        ShowMessage('No capacitors found in schematic.' + #13 +
                    'Check the capacitor ID and tolerance, parameter mapping and package selections.')
    Else If ResistorValues.Count = 0 Then
        ShowMessage('No resistors found.' + #13 +
                    'Check the tolerance, parameter mapping and package selections.')
    Else If CalculateAndDisplayRC(ResistorValues, CapacitorValues, Target, LowPct, HighPct,
                                  RMin, RMax, CMinPF, CMaxPF, MaxResults) Then
    Begin
        ModalResult := FormResults.ShowModal;
        If ModalResult <> mrAbort Then Result := True;   // Back returns to the form
    End;

    CapacitorValues.Free;
    ResistorValues.Free;
    AllowedPkgs.Free;
    NoIgnore.Free;
    IgnoreList.Free;
End;

{..............................................................................}
{ Main entry point                                                             }
{..............................................................................}
Procedure Run;
Var
    Vin, Vout           : Double;
    R1Min, R1Max        : Double;
    R2Min, R2Max        : Double;
    MinCurrent          : Double;
    MaxCurrent          : Double;
    TwoR1, TwoR2       : Boolean;
    MaxResults          : Integer;
    SchValues           : TStringList;
    StdValues           : TStringList;
    R1Values, R2Values  : TStringList;
    R1Schematic         : Boolean;
    R2Schematic         : Boolean;
    AllowedPkgs         : TStringList;
    IgnoreList          : TStringList;
    ModalResult         : Integer;
    UseSchematic        : Boolean;
    ToleranceIdx        : Integer;
    ResMin, ResMax      : Double;
    InputValid          : Boolean;
    ResistorsOK         : Boolean;
    DescParamName       : String;
    DescPrefix          : String;
    ValueParamName      : String;
    PkgParamName        : String;
    TolParamName        : String;
    MaxTolPct           : Double;
Begin
    // Check for schematic server
    If SchServer = Nil Then
    Begin
        ShowMessage('Schematic Server not available.');
        Exit;
    End;

    // Initialize settings file path
    SettingsFilePath := GetSettingsFilePath;

    // Scan all schematic parameters to populate combo boxes
    BeginHourGlass;
    CollectAllParameterNames;
    EndHourGlass;

    If AllParameterNames.Count = 0 Then
    Begin
        ShowMessage('No parameters found in the schematic project.' + #13 +
                   'Ensure a project with schematic documents is open.');
        Exit;
    End;

    // Populate parameter mapping combo boxes
    PopulateParamComboBoxes;

    // Load saved settings (including saved parameter selections)
    LoadSettings;

    // Show main form in a loop (allows "Back" from results)
    While True Do
    Begin
        ModalResult := FormMain.ShowModal;
        If ModalResult <> mrOK Then
        Begin
            AllParameterNames := Nil;
            Exit;
        End;

        // Save settings on every Calculate click
        SaveSettings;

        // Validate parameter selections
        If (FormMain.ComboBoxDescParam.ItemIndex < 0) Or
           (FormMain.ComboBoxValueParam.ItemIndex < 0) Or
           (FormMain.ComboBoxPkgParam.ItemIndex < 0) Then
        Begin
            ShowMessage('Please select parameters for Resistor ID, Value, and Package.');
        End
        Else
        Begin
            // Get the user-selected parameter names
            DescParamName := FormMain.ComboBoxDescParam.Text;
            DescPrefix := FormMain.EditDescPrefix.Text;
            ValueParamName := FormMain.ComboBoxValueParam.Text;
            PkgParamName := FormMain.ComboBoxPkgParam.Text;
            If FormMain.ComboBoxTolParam.ItemIndex >= 0 Then
                TolParamName := FormMain.ComboBoxTolParam.Text
            Else
                TolParamName := '';
            MaxTolPct := GetToleranceFromIndex(FormMain.ComboBoxTolerance.ItemIndex);
            MaxResults := StrToIntDef(FormMain.EditMaxResults.Text, 100);
            UseSchematic := FormMain.RadioButtonSchematic.Checked;
            ToleranceIdx := FormMain.ComboBoxTolerance.ItemIndex;

            If FormMain.PageControlMode.ActivePageIndex = 1 Then
            Begin
                // Resistor Sum tab
                If RunSumMode(DescParamName, DescPrefix, ValueParamName, PkgParamName, TolParamName,
                              MaxTolPct, UseSchematic, ToleranceIdx, MaxResults) Then
                Begin
                    If AllParameterNames <> Nil Then AllParameterNames.Free;
                    AllParameterNames := Nil;
                    Exit;
                End;
            End
            Else If FormMain.PageControlMode.ActivePageIndex = 2 Then
            Begin
                // RC Filter tab
                If RunRCMode(DescParamName, DescPrefix, ValueParamName, PkgParamName, TolParamName,
                             MaxTolPct, FormMain.RadioButtonRCSchematic.Checked, ToleranceIdx, MaxResults) Then
                Begin
                    If AllParameterNames <> Nil Then AllParameterNames.Free;
                    AllParameterNames := Nil;
                    Exit;
                End;
            End
            Else
            Begin
            // Voltage Divider tab
            // Parse numeric input values
            Vin := StrToFloatDef(FormMain.EditVin.Text, 0);
            Vout := StrToFloatDef(FormMain.EditVout.Text, 0);
            R1Min := StrToFloatDef(FormMain.EditR1Min.Text, 10);
            R1Max := StrToFloatDef(FormMain.EditR1Max.Text, 1000000);
            R2Min := StrToFloatDef(FormMain.EditR2Min.Text, 10);
            R2Max := StrToFloatDef(FormMain.EditR2Max.Text, 1000000);
            MinCurrent := StrToFloatDef(FormMain.EditMinCurrent.Text, 0) / 1000000;   // entered in uA
            MaxCurrent := StrToFloatDef(FormMain.EditMaxCurrent.Text, 5) / 1000;      // entered in mA
            TwoR1 := FormMain.CheckBoxTwoR1.Checked;
            TwoR2 := FormMain.CheckBoxTwoR2.Checked;
            MaxResults := StrToIntDef(FormMain.EditMaxResults.Text, 100);
            UseSchematic := FormMain.RadioButtonSchematic.Checked;
            ToleranceIdx := FormMain.ComboBoxTolerance.ItemIndex;

            // Validate voltages
            InputValid := True;
            If (Vin <= 0) Or (Vout <= 0) Then
            Begin
                ShowMessage('Vtop and Vdivider must be positive values.');
                InputValid := False;
            End;

            If InputValid And (Vout >= Vin) Then
            Begin
                ShowMessage('Vdivider must be less than Vtop for a voltage divider.');
                InputValid := False;
            End;

            If InputValid And (MinCurrent > MaxCurrent) Then
            Begin
                ShowMessage('Min divider current (uA) must not be greater than max divider current (mA).');
                InputValid := False;
            End;

            If InputValid Then
            Begin
                If MaxResults < 1 Then MaxResults := 100;
                If MaxResults > 10000 Then MaxResults := 10000;

                IgnoreList := ParseIgnoreList(FormMain.EditIgnoreList.Text);
                SchValues := Nil;
                StdValues := Nil;
                ResistorsOK := True;
                R1Schematic := FormMain.RadioButtonR1Schematic.Checked;
                R2Schematic := FormMain.RadioButtonR2Schematic.Checked;

                // Each side picks its own source; each list is built once at most
                If R1Schematic Or R2Schematic Then
                Begin
                    AllowedPkgs := BuildPackageFilter;
                    SchValues := CollectSchematicValues(False,
                        DescParamName, DescPrefix, ValueParamName, PkgParamName, TolParamName,
                        AllowedPkgs, FormMain.CheckBoxOther.Checked, IgnoreList, MaxTolPct);
                    AllowedPkgs.Free;

                    If SchValues.Count = 0 Then
                    Begin
                        ShowMessage('No resistors found in schematic.' + #13 +
                                   'Check parameter mapping and package selections.');
                        ResistorsOK := False;
                    End;
                End;

                If Not (R1Schematic And R2Schematic) Then
                Begin
                    ResMin := R1Min;
                    If R2Min < ResMin Then ResMin := R2Min;
                    ResMax := R1Max;
                    If R2Max > ResMax Then ResMax := R2Max;
                    StdValues := GenerateStandardValues(ToleranceIdx, ResMin, ResMax, IgnoreList);
                End;

                If R1Schematic Then R1Values := SchValues Else R1Values := StdValues;
                If R2Schematic Then R2Values := SchValues Else R2Values := StdValues;

                If ResistorsOK Then
                Begin
                    If CalculateAndDisplay(R1Values, R2Values, Vin, Vout, R1Min, R1Max, R2Min, R2Max,
                                           MinCurrent, MaxCurrent, TwoR1, TwoR2,
                                           FormMain.CheckBoxVtopAtLeast.Checked, MaxResults) Then
                        ModalResult := FormResults.ShowModal
                    Else
                        ModalResult := mrAbort;   // nothing found: back to the form
                End;

                If SchValues <> Nil Then SchValues.Free;
                If StdValues <> Nil Then StdValues.Free;
                IgnoreList.Free;

                If ResistorsOK And (ModalResult <> mrAbort) Then
                Begin
                    If AllParameterNames <> Nil Then AllParameterNames.Free;
                    AllParameterNames := Nil;
                    Exit;
                End;
            End;
            End; // End of Voltage Divider tab
        End;
    End;
End;

End.
