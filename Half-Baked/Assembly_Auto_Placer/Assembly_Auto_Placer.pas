{..............................................................................}
{ Summary   Assembly Auto Placer                                               }
{                                                                              }
{           Rotates, resizes and centres the component designators on the      }
{           Top Assembly and Bottom Assembly layers so that each one sits      }
{           inside its component's assembly outline:                           }
{             - Orientation follows the outline's longer side. Horizontal      }
{               text has its bottom facing down. Vertical text has its bottom  }
{               facing left and its top facing right. Bottom assembly text is  }
{               mirrored, so it is oriented as seen from the bottom of the     }
{               board.                                                         }
{             - The text is scaled to the largest size that fits inside the    }
{               outline with the requested padding, then centred on it.        }
{             - Text in Frame mode is switched to String mode.                 }
{                                                                              }
{           The outline is the footprint's geometry on the assembly layer.     }
{           Connected primitives are grouped, and groups much smaller than     }
{           the body outline (pin 1 dots and arrows) are ignored, so a mark    }
{           outside the body does not pull the text off centre. Round          }
{           outlines are fitted as circles, and components at odd angles       }
{           (e.g. 45 deg) are fitted inside their rotated outline.             }
{                                                                              }
{           The assembly layers are the mechanical layers named like "Top      }
{           Assembly" and "Bottom Assembly". Each layer is processed on its    }
{           own; bottom assembly text is treated as mirrored. The              }
{           dialog choices are stored in AssemblyAutoPlacer.ini in the Altium  }
{           application data folder. All changes are one undo step.            }
{                                                                              }
{ Usage:    Run the Run procedure to launch the dialog                         }
{                                                                              }
{ Version:  2.0                                                                }
{ Created:  2026                                                               }
{..............................................................................}

Interface

Type
  TFormAssemblyAutoPlacer = class(TForm)
    GroupBoxLayers       : TGroupBox;
    CheckBoxTop          : TCheckBox;
    CheckBoxBottom       : TCheckBox;
    CheckBoxSelectedOnly : TCheckBox;
    LabelPadding         : TLabel;
    EditPadding          : TEdit;
    LabelPaddingUnits    : TLabel;
    LabelMaxHeight       : TLabel;
    EditMaxHeight        : TEdit;
    LabelUnits           : TLabel;
    Bevel1               : TBevel;
    ButtonApply          : TButton;
    ButtonClose          : TButton;
    LabelStatus          : TLabel;
    procedure ButtonApplyClick(Sender: TObject);
    procedure ButtonCloseClick(Sender: TObject);
  End;

Const
    SCRIPT_REV      = 'rev 2';
    STROKE_RATIO    = 0.125; // stroke font line width as a fraction of text height
    MARKER_FRACTION = 0.3;   // outline groups smaller than this fraction of the largest are marks
    JOIN_TOL        = 0.5;   // mils: line ends this close belong to the same outline group
    SQUARE_TOL      = 0.01;  // sides within 1% count as square; square outlines get horizontal text

Var
    FormAssemblyAutoPlacer : TFormAssemblyAutoPlacer;
    Board       : IPCB_Board;
    TopAsmLayer : TLayer;   // 0 when the board has no top assembly layer
    BotAsmLayer : TLayer;

    // Outline primitives of the component being processed. Values are mils
    // stored as text: variant integer coordinates overflow when multiplied.
    //   'T' track: V1..V4 = x1, y1, x2, y2
    //   'A' arc:   V1..V5 = centre x, centre y, radius, start angle, sweep
    //   'B' box:   V1..V4 = left, bottom, right, top (fills and regions)
    PrimKind  : TStringList;
    PrimV1, PrimV2, PrimV3, PrimV4, PrimV5 : TStringList;
    PrimWidth : TStringList;
    PrimEndX0, PrimEndY0, PrimEndX1, PrimEndY1 : TStringList;  // line ends, tracks and open arcs
    PrimGroup : TStringList;  // group root of each primitive
    PrimKeep  : TStringList;  // '1' when the primitive is part of the body outline

    // Results of the helpers below (DelphiScript functions return one value)
    BoxX1, BoxY1, BoxX2, BoxY2     : Double;  // bounding box in a rotated frame, mils
    TextX1, TextY1, TextX2, TextY2 : Double;  // text bounding box, mils
    OutlineIsCircle : Boolean;
    OutlineCX, OutlineCY : Double;            // outline centre, mils
    OutlineAngle    : Double;                 // frame angle of a rectangular outline, degrees
    OutlineHalfA    : Double;                 // half size along the frame x axis, inside edge, mils
    OutlineHalfB    : Double;                 // half size along the frame y axis, inside edge, mils
    OutlineRadius   : Double;                 // inside radius of a round outline, mils

Implementation

{..............................................................................}
{ Settings persistence (non-volatile dialog choices)                           }
{..............................................................................}
Function GetSettingsFilePath(Dummy : Integer) : String;
Var
    Folder : String;
Begin
    Folder := SpecialFolder_AltiumApplicationData;
    If (Folder <> '') And (Copy(Folder, Length(Folder), 1) <> '\') Then
        Folder := Folder + '\';
    Result := Folder + 'AssemblyAutoPlacer.ini';
End;

Function CurrentUnitName(Dummy : Integer) : String;
Begin
    If Board.DisplayUnit = eImperial Then
        Result := 'mils'
    Else
        Result := 'mm';
End;

Procedure LoadSettings(Dummy : Integer);
Var
    IniFile    : TIniFile;
    Path       : String;
    SavedUnit  : String;
    HeightText : String;
    Height     : Double;
Begin
    Path := GetSettingsFilePath(0);
    If Not FileExists(Path) Then Exit;

    IniFile := TIniFile.Create(Path);
    Try
        If FormAssemblyAutoPlacer.CheckBoxTop.Enabled Then
            FormAssemblyAutoPlacer.CheckBoxTop.Checked :=
                (IniFile.ReadString('Settings', 'Top', '1') = '1');
        If FormAssemblyAutoPlacer.CheckBoxBottom.Enabled Then
            FormAssemblyAutoPlacer.CheckBoxBottom.Checked :=
                (IniFile.ReadString('Settings', 'Bottom', '1') = '1');
        FormAssemblyAutoPlacer.CheckBoxSelectedOnly.Checked :=
            (IniFile.ReadString('Settings', 'SelectedOnly', '0') = '1');
        FormAssemblyAutoPlacer.EditPadding.Text :=
            IniFile.ReadString('Settings', 'Padding', FormAssemblyAutoPlacer.EditPadding.Text);

        HeightText := IniFile.ReadString('Settings', 'MaxHeight', '');
        SavedUnit  := IniFile.ReadString('Settings', 'Unit', CurrentUnitName(0));
        If HeightText <> '' Then
        Begin
            // Convert the saved height if the board display unit has changed
            Try
                Height := StrToFloat(HeightText);
                If (SavedUnit = 'mm') And (CurrentUnitName(0) = 'mils') Then
                    Height := Height / 0.0254
                Else If (SavedUnit = 'mils') And (CurrentUnitName(0) = 'mm') Then
                    Height := Height * 0.0254;
                FormAssemblyAutoPlacer.EditMaxHeight.Text := FloatToStr(Height);
            Except
                FormAssemblyAutoPlacer.EditMaxHeight.Text := HeightText;
            End;
        End;
    Finally
        IniFile.Free;
    End;
End;

Function BoolToIni(Value : Boolean) : String;
Begin
    If Value Then Result := '1' Else Result := '0';
End;

Procedure SaveSettings(Dummy : Integer);
Var
    IniFile : TIniFile;
Begin
    IniFile := TIniFile.Create(GetSettingsFilePath(0));
    Try
        IniFile.WriteString('Settings', 'Top', BoolToIni(FormAssemblyAutoPlacer.CheckBoxTop.Checked));
        IniFile.WriteString('Settings', 'Bottom', BoolToIni(FormAssemblyAutoPlacer.CheckBoxBottom.Checked));
        IniFile.WriteString('Settings', 'SelectedOnly', BoolToIni(FormAssemblyAutoPlacer.CheckBoxSelectedOnly.Checked));
        IniFile.WriteString('Settings', 'Padding', FormAssemblyAutoPlacer.EditPadding.Text);
        IniFile.WriteString('Settings', 'MaxHeight', FormAssemblyAutoPlacer.EditMaxHeight.Text);
        IniFile.WriteString('Settings', 'Unit', CurrentUnitName(0));
    Finally
        IniFile.Free;
    End;
End;

{..............................................................................}
{ Assembly layers                                                              }
{..............................................................................}

{ Finds the Top Assembly and Bottom Assembly mechanical layers by name: an
  enabled mechanical layer whose name contains ASSEMBLY (or ASSY) and TOP or BOT }
Procedure FindAssemblyLayers(Dummy : Integer);
Var
    LayerIterator : IPCB_LayerObjectIterator;
    LayerObj      : IPCB_MechanicalLayer;
    Layer         : TLayer;
    LName         : String;
Begin
    TopAsmLayer := 0;
    BotAsmLayer := 0;

    LayerIterator := Board.MechanicalLayerIterator;
    While LayerIterator.Next Do
    Begin
        LayerObj := LayerIterator.LayerObject;
        Layer := LayerIterator.Layer;
        If LayerObj.MechanicalLayerEnabled Then
        Begin
            LName := UpperCase(Board.LayerName(Layer));
            If (Pos('ASSEMBLY', LName) > 0) Or (Pos('ASSY', LName) > 0) Then
            Begin
                If (Pos('TOP', LName) > 0) And (TopAsmLayer = 0) Then
                    TopAsmLayer := Layer
                Else If (Pos('BOT', LName) > 0) And (BotAsmLayer = 0) Then
                    BotAsmLayer := Layer;
            End;
        End;
    End;
End;

{..............................................................................}
{ Outline primitives                                                           }
{..............................................................................}

Function NormalizeDeg(A : Double) : Double;
Begin
    Result := A;
    While Result < 0 Do
        Result := Result + 360;
    While Result >= 360 Do
        Result := Result - 360;
End;

Function Radians(Degrees : Double) : Double;
Begin
    Result := Degrees * Pi / 180;
End;

Function MinF(A, B : Double) : Double;
Begin
    If A < B Then Result := A Else Result := B;
End;

Function MaxF(A, B : Double) : Double;
Begin
    If A > B Then Result := A Else Result := B;
End;

Function ListFloat(List : TStringList; I : Integer) : Double;
Begin
    Result := StrToFloat(List.Strings[I]);
End;

Procedure CreatePrimLists(Dummy : Integer);
Begin
    PrimKind  := TStringList.Create;
    PrimV1    := TStringList.Create;
    PrimV2    := TStringList.Create;
    PrimV3    := TStringList.Create;
    PrimV4    := TStringList.Create;
    PrimV5    := TStringList.Create;
    PrimWidth := TStringList.Create;
    PrimEndX0 := TStringList.Create;
    PrimEndY0 := TStringList.Create;
    PrimEndX1 := TStringList.Create;
    PrimEndY1 := TStringList.Create;
    PrimGroup := TStringList.Create;
    PrimKeep  := TStringList.Create;
End;

Procedure ClearPrims(Dummy : Integer);
Begin
    PrimKind.Clear;
    PrimV1.Clear;
    PrimV2.Clear;
    PrimV3.Clear;
    PrimV4.Clear;
    PrimV5.Clear;
    PrimWidth.Clear;
    PrimEndX0.Clear;
    PrimEndY0.Clear;
    PrimEndX1.Clear;
    PrimEndY1.Clear;
    PrimGroup.Clear;
    PrimKeep.Clear;
End;

Procedure FreePrimLists(Dummy : Integer);
Begin
    PrimKind.Free;
    PrimV1.Free;
    PrimV2.Free;
    PrimV3.Free;
    PrimV4.Free;
    PrimV5.Free;
    PrimWidth.Free;
    PrimEndX0.Free;
    PrimEndY0.Free;
    PrimEndX1.Free;
    PrimEndY1.Free;
    PrimGroup.Free;
    PrimKeep.Free;
End;

Procedure AddPrim(Kind : String; V1, V2, V3, V4, V5, W, EX0, EY0, EX1, EY1 : Double);
Begin
    PrimKind.Add(Kind);
    PrimV1.Add(FloatToStr(V1));
    PrimV2.Add(FloatToStr(V2));
    PrimV3.Add(FloatToStr(V3));
    PrimV4.Add(FloatToStr(V4));
    PrimV5.Add(FloatToStr(V5));
    PrimWidth.Add(FloatToStr(W));
    PrimEndX0.Add(FloatToStr(EX0));
    PrimEndY0.Add(FloatToStr(EY0));
    PrimEndX1.Add(FloatToStr(EX1));
    PrimEndY1.Add(FloatToStr(EY1));
End;

{ Stores a track, arc, fill or region from the assembly layer, in mils }
Procedure AddOutlinePrimitive(Prim : IPCB_Primitive);
Var
    Track : IPCB_Track;
    Arc   : IPCB_Arc;
    Rect  : TCoordRect;
    CX, CY, R, StartA, Sweep : Double;
Begin
    If Prim.ObjectId = eTrackObject Then
    Begin
        Track := Prim;
        AddPrim('T', Track.X1 / 10000, Track.Y1 / 10000, Track.X2 / 10000, Track.Y2 / 10000, 0,
                Track.Width / 10000,
                Track.X1 / 10000, Track.Y1 / 10000, Track.X2 / 10000, Track.Y2 / 10000);
    End
    Else If Prim.ObjectId = eArcObject Then
    Begin
        Arc := Prim;
        CX := Arc.XCenter / 10000;
        CY := Arc.YCenter / 10000;
        R  := Arc.Radius / 10000;
        StartA := Arc.StartAngle;
        Sweep  := NormalizeDeg(Arc.EndAngle - StartA);
        If Sweep < 0.001 Then Sweep := 360;
        AddPrim('A', CX, CY, R, StartA, Sweep, Arc.LineWidth / 10000,
                CX + R * Cos(Radians(StartA)), CY + R * Sin(Radians(StartA)),
                CX + R * Cos(Radians(StartA + Sweep)), CY + R * Sin(Radians(StartA + Sweep)));
    End
    Else If (Prim.ObjectId = eFillObject) Or (Prim.ObjectId = eRegionObject) Then
    Begin
        Rect := Prim.BoundingRectangle;
        AddPrim('B', Rect.Left / 10000, Rect.Bottom / 10000, Rect.Right / 10000, Rect.Top / 10000, 0,
                0, 0, 0, 0, 0);
    End;
End;

{ True for tracks and open arcs, which can join other primitives end to end }
Function PrimHasEnds(I : Integer) : Boolean;
Begin
    Result := (PrimKind.Strings[I] = 'T') Or
              ((PrimKind.Strings[I] = 'A') And (ListFloat(PrimV5, I) < 359.999));
End;

Function EndsMeet(X1, Y1, X2, Y2 : Double) : Boolean;
Begin
    Result := (Abs(X1 - X2) <= JOIN_TOL) And (Abs(Y1 - Y2) <= JOIN_TOL);
End;

Function PrimsTouch(I, J : Integer) : Boolean;
Var
    IX0, IY0, IX1, IY1, JX0, JY0, JX1, JY1 : Double;
Begin
    IX0 := ListFloat(PrimEndX0, I);  IY0 := ListFloat(PrimEndY0, I);
    IX1 := ListFloat(PrimEndX1, I);  IY1 := ListFloat(PrimEndY1, I);
    JX0 := ListFloat(PrimEndX0, J);  JY0 := ListFloat(PrimEndY0, J);
    JX1 := ListFloat(PrimEndX1, J);  JY1 := ListFloat(PrimEndY1, J);
    Result := EndsMeet(IX0, IY0, JX0, JY0) Or EndsMeet(IX0, IY0, JX1, JY1) Or
              EndsMeet(IX1, IY1, JX0, JY0) Or EndsMeet(IX1, IY1, JX1, JY1);
End;

Function GroupRoot(I : Integer) : Integer;
Begin
    Result := I;
    While StrToInt(PrimGroup.Strings[Result]) <> Result Do
        Result := StrToInt(PrimGroup.Strings[Result]);
End;

{ Groups primitives that join end to end, leaving each entry of PrimGroup
  holding the index of its group's root }
Procedure GroupPrims(Dummy : Integer);
Var
    I, J, N, RootI, RootJ : Integer;
Begin
    N := PrimKind.Count;
    PrimGroup.Clear;
    For I := 0 To N - 1 Do
        PrimGroup.Add(IntToStr(I));

    For I := 0 To N - 1 Do
    Begin
        If Not PrimHasEnds(I) Then Continue;
        For J := I + 1 To N - 1 Do
        Begin
            If Not PrimHasEnds(J) Then Continue;
            RootI := GroupRoot(I);
            RootJ := GroupRoot(J);
            If (RootI <> RootJ) And PrimsTouch(I, J) Then
                PrimGroup.Strings[RootI] := IntToStr(RootJ);
        End;
    End;

    For I := 0 To N - 1 Do
        PrimGroup.Strings[I] := IntToStr(GroupRoot(I));
End;

Procedure ResetBox(Dummy : Integer);
Begin
    BoxX1 := 1E12;
    BoxY1 := 1E12;
    BoxX2 := -1E12;
    BoxY2 := -1E12;
End;

{ Adds a point to the box, in a frame rotated by the angle whose cosine and
  sine are C and S }
Procedure AddPointToBox(X, Y, C, S : Double);
Var
    XR, YR : Double;
Begin
    XR := X * C + Y * S;
    YR := Y * C - X * S;
    If XR < BoxX1 Then BoxX1 := XR;
    If XR > BoxX2 Then BoxX2 := XR;
    If YR < BoxY1 Then BoxY1 := YR;
    If YR > BoxY2 Then BoxY2 := YR;
End;

{ Adds primitive I to the box, in a frame rotated by Angle degrees }
Procedure AddPrimToBox(I : Integer; Angle : Double);
Var
    C, S, CX, CY, R, StartA, Sweep, Offset : Double;
    K    : Integer;
    Kind : String;
Begin
    C := Cos(Radians(Angle));
    S := Sin(Radians(Angle));
    Kind := PrimKind.Strings[I];

    If Kind = 'T' Then
    Begin
        AddPointToBox(ListFloat(PrimV1, I), ListFloat(PrimV2, I), C, S);
        AddPointToBox(ListFloat(PrimV3, I), ListFloat(PrimV4, I), C, S);
    End
    Else If Kind = 'B' Then
    Begin
        AddPointToBox(ListFloat(PrimV1, I), ListFloat(PrimV2, I), C, S);
        AddPointToBox(ListFloat(PrimV3, I), ListFloat(PrimV2, I), C, S);
        AddPointToBox(ListFloat(PrimV1, I), ListFloat(PrimV4, I), C, S);
        AddPointToBox(ListFloat(PrimV3, I), ListFloat(PrimV4, I), C, S);
    End
    Else
    Begin
        CX     := ListFloat(PrimV1, I);
        CY     := ListFloat(PrimV2, I);
        R      := ListFloat(PrimV3, I);
        StartA := ListFloat(PrimV4, I);
        Sweep  := ListFloat(PrimV5, I);
        AddPointToBox(CX + R * Cos(Radians(StartA)), CY + R * Sin(Radians(StartA)), C, S);
        AddPointToBox(CX + R * Cos(Radians(StartA + Sweep)), CY + R * Sin(Radians(StartA + Sweep)), C, S);
        // The arc reaches its extremes along the frame axes at Angle + k * 90
        For K := 0 To 3 Do
        Begin
            Offset := NormalizeDeg(Angle + K * 90 - StartA);
            If Offset <= Sweep Then
                AddPointToBox(CX + R * Cos(Radians(StartA + Offset)),
                              CY + R * Sin(Radians(StartA + Offset)), C, S);
        End;
    End;
End;

{ Marks the primitives that belong to the body outline: every group at least
  MARKER_FRACTION the size of the largest group. Smaller groups are pin 1
  marks and the like }
Procedure MarkOutlinePrims(Dummy : Integer);
Var
    I, J, N   : Integer;
    GroupSize : TStringList;
    Biggest   : Double;
    Size      : Double;
Begin
    N := PrimKind.Count;
    GroupSize := TStringList.Create;
    Biggest := 0;

    For I := 0 To N - 1 Do
    Begin
        Size := 0;
        If StrToInt(PrimGroup.Strings[I]) = I Then
        Begin
            ResetBox(0);
            For J := 0 To N - 1 Do
                If StrToInt(PrimGroup.Strings[J]) = I Then
                    AddPrimToBox(J, 0);
            Size := MaxF(BoxX2 - BoxX1, BoxY2 - BoxY1);
            If Size > Biggest Then Biggest := Size;
        End;
        GroupSize.Add(FloatToStr(Size));
    End;

    PrimKeep.Clear;
    For I := 0 To N - 1 Do
    Begin
        If ListFloat(GroupSize, StrToInt(PrimGroup.Strings[I])) >= MARKER_FRACTION * Biggest Then
            PrimKeep.Add('1')
        Else
            PrimKeep.Add('0');
    End;

    GroupSize.Free;
End;

{ Works out the body outline from the collected primitives and fills in the
  Outline* variables. Returns False when there is no usable outline }
Function AnalyseOutline(CompRotation : Double) : Boolean;
Var
    I, N, K, First : Integer;
    HalfW, W       : Double;
    Offset, Angle  : Double;
    Area, BestArea : Double;
    C, S, FX, FY   : Double;
Begin
    Result := False;
    N := PrimKind.Count;
    If N = 0 Then Exit;

    GroupPrims(0);
    MarkOutlinePrims(0);

    // Padding is measured from the inside edge of the outline line
    HalfW := -1;
    For I := 0 To N - 1 Do
    Begin
        If PrimKeep.Strings[I] <> '1' Then Continue;
        W := ListFloat(PrimWidth, I);
        If (W > 0) And ((HalfW < 0) Or (W / 2 < HalfW)) Then
            HalfW := W / 2;
    End;
    If HalfW < 0 Then HalfW := 0;

    // Round outline: every kept primitive is an arc on the same circle
    OutlineIsCircle := True;
    First := -1;
    For I := 0 To N - 1 Do
    Begin
        If PrimKeep.Strings[I] <> '1' Then Continue;
        If PrimKind.Strings[I] <> 'A' Then
            OutlineIsCircle := False
        Else If First < 0 Then
            First := I
        Else If (Abs(ListFloat(PrimV1, I) - ListFloat(PrimV1, First)) > JOIN_TOL) Or
                (Abs(ListFloat(PrimV2, I) - ListFloat(PrimV2, First)) > JOIN_TOL) Or
                (Abs(ListFloat(PrimV3, I) - ListFloat(PrimV3, First)) > JOIN_TOL) Then
            OutlineIsCircle := False;
    End;

    If OutlineIsCircle Then
    Begin
        OutlineCX     := ListFloat(PrimV1, First);
        OutlineCY     := ListFloat(PrimV2, First);
        OutlineRadius := ListFloat(PrimV3, First) - HalfW;
        Result := OutlineRadius > 0;
        Exit;
    End;

    // Rectangular outline. A component at an odd angle (e.g. 45 deg) has its
    // outline at that angle, or at its mirror image on the bottom side, so
    // both frames are tried and the tighter fit wins
    Offset := NormalizeDeg(CompRotation);
    While Offset >= 90 Do
        Offset := Offset - 90;
    If (Offset < 0.01) Or (Offset > 89.99) Then Offset := 0;

    BestArea := -1;
    For K := 0 To 1 Do
    Begin
        If K = 0 Then
            Angle := Offset
        Else
            Angle := 90 - Offset;
        If (K = 1) And (Offset = 0) Then Continue;

        ResetBox(0);
        For I := 0 To N - 1 Do
            If PrimKeep.Strings[I] = '1' Then
                AddPrimToBox(I, Angle);
        Area := (BoxX2 - BoxX1) * (BoxY2 - BoxY1);

        If (BestArea < 0) Or (Area < BestArea - 0.001) Then
        Begin
            BestArea     := Area;
            OutlineAngle := Angle;
            OutlineHalfA := (BoxX2 - BoxX1) / 2 - HalfW;
            OutlineHalfB := (BoxY2 - BoxY1) / 2 - HalfW;
            FX := (BoxX1 + BoxX2) / 2;
            FY := (BoxY1 + BoxY2) / 2;
            C  := Cos(Radians(Angle));
            S  := Sin(Radians(Angle));
            OutlineCX := FX * C - FY * S;
            OutlineCY := FX * S + FY * C;
        End;
    End;

    Result := (OutlineHalfA > 0) And (OutlineHalfB > 0);
End;

{..............................................................................}
{ Designator placement                                                         }
{..............................................................................}

{ True for the outline whose longer side is vertical on screen. Square and
  round outlines get horizontal text }
Function OutlineIsVertical(Dummy : Integer) : Boolean;
Var
    C, S, WorldW, WorldH : Double;
Begin
    Result := False;
    If OutlineIsCircle Then Exit;
    C := Abs(Cos(Radians(OutlineAngle)));
    S := Abs(Sin(Radians(OutlineAngle)));
    WorldW := OutlineHalfA * C + OutlineHalfB * S;
    WorldH := OutlineHalfA * S + OutlineHalfB * C;
    Result := WorldH > WorldW * (1 + SQUARE_TOL);
End;

{ Padding in mils: a percentage of the outline's smaller side }
Function OutlinePadding(PadPercent : Double) : Double;
Begin
    If OutlineIsCircle Then
        Result := 2 * OutlineRadius * PadPercent / 100
    Else
        Result := 2 * MinF(OutlineHalfA, OutlineHalfB) * PadPercent / 100;
End;

{ Scale factor that makes a text box of BoxW x BoxH mils (screen axes) just
  fit inside the outline less Pad mils on every side }
Function FitScale(BoxW, BoxH, Pad : Double) : Double;
Var
    A, B, C, S : Double;
Begin
    If OutlineIsCircle Then
        Result := (OutlineRadius - Pad) / Sqrt(BoxW * BoxW / 4 + BoxH * BoxH / 4)
    Else
    Begin
        A := OutlineHalfA - Pad;
        B := OutlineHalfB - Pad;
        C := Abs(Cos(Radians(OutlineAngle)));
        S := Abs(Sin(Radians(OutlineAngle)));
        Result := MinF(A / (BoxW / 2 * C + BoxH / 2 * S), B / (BoxW / 2 * S + BoxH / 2 * C));
    End;
End;

{ Reads the text's bounding box into TextX1..TextY2, in mils }
Procedure MeasureText(Txt : IPCB_Text);
Var
    Rec : TCoordRect;
Begin
    Rec := Txt.BoundingRectangle;
    TextX1 := Rec.Left / 10000;
    TextY1 := Rec.Bottom / 10000;
    TextX2 := Rec.Right / 10000;
    TextY2 := Rec.Top / 10000;
End;

{ Sets the text height (internal units) and a matching stroke width, then has
  Altium recompute the text box. Altium keeps the box centre where it was }
Procedure SetTextHeight(Txt : IPCB_Text; Height : Double);
Var
    W : Integer;
Begin
    Txt.Size := Round(Height);
    W := Round(Height * STROKE_RATIO / 100) * 100;
    If W < 100 Then W := 100;
    Txt.Width := W;
    Txt.SetState_XSizeYSize;
End;

{ Rotates, sizes and centres one designator inside the analysed outline.
  Mirrored is True on the bottom assembly layer. MaxHeight is in internal
  units, 0 for no limit }
Procedure PlaceDesignator(Comp : IPCB_Component; Txt : IPCB_Text; Mirrored : Boolean; PadPercent, MaxHeight : Double);
Var
    Pad, Scale, Height : Double;
    Pass : Integer;
Begin
    Pad := OutlinePadding(PadPercent);

    // The component's own designator would snap back to its autoposition
    If Comp.Name <> Nil Then
        If Comp.Name.I_ObjectAddress = Txt.I_ObjectAddress Then
        Begin
            PCBServer.SendMessageToRobots(Comp.I_ObjectAddress, c_Broadcast, PCBM_BeginModify, c_NoEventData);
            Comp.ChangeNameAutoposition(eAutoPos_Manual);
            PCBServer.SendMessageToRobots(Comp.I_ObjectAddress, c_Broadcast, PCBM_EndModify, c_NoEventData);
        End;

    PCBServer.SendMessageToRobots(Txt.I_ObjectAddress, c_Broadcast, PCBM_BeginModify, c_NoEventData);

    // String, not Frame
    Txt.SetState_Multiline(False);

    // Horizontal: bottom of the text faces down. Vertical: bottom faces left,
    // top faces right. Bottom side text is mirrored and read from the bottom
    // of the board, where left and right swap
    If Not OutlineIsVertical(0) Then
        Txt.Rotation := 0
    Else If Mirrored Then
        Txt.Rotation := 90
    Else
        Txt.Rotation := 270;

    // The text box grows in proportion to the height, so one measurement gives
    // the size. The second pass trims any overshoot from rounding
    SetTextHeight(Txt, Txt.Size);
    For Pass := 1 To 2 Do
    Begin
        MeasureText(Txt);
        Scale := FitScale(TextX2 - TextX1, TextY2 - TextY1, Pad);
        If (Pass = 1) Or (Scale < 1) Then
        Begin
            Height := Txt.Size * Scale;
            If (MaxHeight > 0) And (Height > MaxHeight) Then
                Height := MaxHeight;
            Height := Trunc(Height / 1000) * 1000;  // round down to 0.1 mil
            If Height < 1000 Then Height := 1000;
            SetTextHeight(Txt, Height);
        End;
    End;

    // Centre on the outline
    MeasureText(Txt);
    Txt.MoveByXY(Round((OutlineCX - (TextX1 + TextX2) / 2) * 10000),
                 Round((OutlineCY - (TextY1 + TextY2) / 2) * 10000));
    Txt.GraphicallyInvalidate;

    PCBServer.SendMessageToRobots(Txt.I_ObjectAddress, c_Broadcast, PCBM_EndModify, c_NoEventData);
End;

{ True for the component designator and for .Designator special strings,
  which may report their converted value as Text }
Function IsDesignatorText(Txt : IPCB_Text) : Boolean;
Begin
    Result := True;
    If Txt.IsDesignator Then Exit;
    If UpperCase(Txt.UnderlyingString) = '.DESIGNATOR' Then Exit;
    If UpperCase(Txt.Text) = '.DESIGNATOR' Then Exit;
    Result := False;
End;

Function TextInList(Texts : TInterfaceList; Txt : IPCB_Text) : Boolean;
Var
    I     : Integer;
    Other : IPCB_Text;
Begin
    Result := True;
    For I := 0 To Texts.Count - 1 Do
    Begin
        Other := Texts.Items[I];
        If Other.I_ObjectAddress = Txt.I_ObjectAddress Then Exit;
    End;
    Result := False;
End;

{ Places the designators on one assembly layer. Mirrored is True for the
  bottom assembly layer. Adds a line to Skipped for each component whose
  designator could not be placed. Returns the number of designators placed }
Function ProcessLayer(Layer : TLayer; Mirrored : Boolean; Comps : TInterfaceList; PadPercent, MaxHeight : Double;
                      Skipped : TStringList) : Integer;
Var
    I, J    : Integer;
    Comp    : IPCB_Component;
    GrpIter : IPCB_GroupIterator;
    Prim    : IPCB_Primitive;
    Txt     : IPCB_Text;
    Texts   : TInterfaceList;
Begin
    Result := 0;
    Texts := TInterfaceList.Create;

    For I := 0 To Comps.Count - 1 Do
    Begin
        Comp := Comps.Items[I];
        ClearPrims(0);
        Texts.Clear;

        GrpIter := Comp.GroupIterator_Create;
        GrpIter.AddFilter_ObjectSet(MkSet(eTrackObject, eArcObject, eFillObject, eRegionObject, eTextObject));
        Prim := GrpIter.FirstPCBObject;
        While Prim <> Nil Do
        Begin
            If Prim.Layer = Layer Then
            Begin
                If Prim.ObjectId = eTextObject Then
                Begin
                    Txt := Prim;
                    If IsDesignatorText(Txt) And (Not Txt.IsHidden) Then
                        Texts.Add(Txt);
                End
                Else
                    AddOutlinePrimitive(Prim);
            End;
            Prim := GrpIter.NextPCBObject;
        End;
        Comp.GroupIterator_Destroy(GrpIter);

        // The component's own designator, if it has been put on this layer
        If Comp.Name <> Nil Then
            If (Comp.Name.Layer = Layer) And (Not Comp.Name.IsHidden) Then
                If Not TextInList(Texts, Comp.Name) Then
                    Texts.Add(Comp.Name);

        If Texts.Count = 0 Then Continue;

        If Not AnalyseOutline(Comp.Rotation) Then
        Begin
            Skipped.Add(Comp.Name.Text + ': no outline on ' + Board.LayerName(Layer));
            Continue;
        End;

        For J := 0 To Texts.Count - 1 Do
        Begin
            Txt := Texts.Items[J];
            PlaceDesignator(Comp, Txt, Mirrored, PadPercent, MaxHeight);
            Inc(Result);
        End;
    End;

    Texts.Free;
End;

{ Places the designators on the chosen assembly layers of Board as one undo
  step. MaxHeight is in internal units, 0 for no limit. Returns a summary;
  Skipped receives one line per component left alone }
Function PlaceAssemblyDesignators(DoTop, DoBottom, SelectedOnly : Boolean; PadPercent, MaxHeight : Double;
                                  Skipped : TStringList) : String;
Var
    Iterator  : IPCB_BoardIterator;
    Comp      : IPCB_Component;
    Comps     : TInterfaceList;
    TopCount  : Integer;
    BotCount  : Integer;
Begin
    Comps := TInterfaceList.Create;
    Iterator := Board.BoardIterator_Create;
    Iterator.AddFilter_ObjectSet(MkSet(eComponentObject));
    Iterator.AddFilter_AllLayers;
    Iterator.AddFilter_Method(eProcessAll);
    Comp := Iterator.FirstPCBObject;
    While Comp <> Nil Do
    Begin
        If (Not SelectedOnly) Or Comp.Selected Then
            Comps.Add(Comp);
        Comp := Iterator.NextPCBObject;
    End;
    Board.BoardIterator_Destroy(Iterator);

    TopCount := 0;
    BotCount := 0;
    CreatePrimLists(0);
    PCBServer.PreProcess;
    Try
        // Each layer on its own: bottom assembly text is mirrored
        If DoTop And (TopAsmLayer <> 0) Then
            TopCount := ProcessLayer(TopAsmLayer, False, Comps, PadPercent, MaxHeight, Skipped);
        If DoBottom And (BotAsmLayer <> 0) Then
            BotCount := ProcessLayer(BotAsmLayer, True, Comps, PadPercent, MaxHeight, Skipped);
    Finally
        PCBServer.PostProcess;
        FreePrimLists(0);
        Comps.Free;
    End;

    Result := 'Placed ' + IntToStr(TopCount) + ' top and ' + IntToStr(BotCount) + ' bottom designator(s).';
    If Skipped.Count > 0 Then
        Result := Result + ' Skipped ' + IntToStr(Skipped.Count) + '.';
End;

{..............................................................................}
{ Apply button                                                                 }
{..............................................................................}
Procedure TFormAssemblyAutoPlacer.ButtonApplyClick(Sender: TObject);
Var
    PadPercent  : Double;
    MaxHeight   : Double;
    HeightValue : Double;
    Skipped     : TStringList;
    Summary     : String;
Begin
    If Board = Nil Then Exit;

    If Not (FormAssemblyAutoPlacer.CheckBoxTop.Checked Or FormAssemblyAutoPlacer.CheckBoxBottom.Checked) Then
    Begin
        ShowMessage('Please check at least one assembly layer.');
        Exit;
    End;

    Try
        PadPercent := StrToFloat(FormAssemblyAutoPlacer.EditPadding.Text);
    Except
        ShowMessage('Please enter a valid padding percentage (e.g. 10).');
        Exit;
    End;
    If (PadPercent < 0) Or (PadPercent > 40) Then
    Begin
        ShowMessage('Padding must be between 0 and 40 percent.');
        Exit;
    End;

    HeightValue := 0;
    If Trim(FormAssemblyAutoPlacer.EditMaxHeight.Text) <> '' Then
    Begin
        Try
            HeightValue := StrToFloat(FormAssemblyAutoPlacer.EditMaxHeight.Text);
        Except
            ShowMessage('Please enter a valid maximum text height, or 0 for no limit.');
            Exit;
        End;
    End;
    If HeightValue < 0 Then HeightValue := 0;
    If Board.DisplayUnit = eImperial Then
        MaxHeight := MilsToCoord(HeightValue)
    Else
        MaxHeight := MMsToCoord(HeightValue);

    SaveSettings(0);

    Skipped := TStringList.Create;
    Summary := PlaceAssemblyDesignators(FormAssemblyAutoPlacer.CheckBoxTop.Checked,
                                        FormAssemblyAutoPlacer.CheckBoxBottom.Checked,
                                        FormAssemblyAutoPlacer.CheckBoxSelectedOnly.Checked,
                                        PadPercent, MaxHeight, Skipped);

    Board.ViewManager_FullUpdate;
    Client.SendMessage('PCB:Zoom', 'Action=Redraw', 255, Client.CurrentView);

    FormAssemblyAutoPlacer.LabelStatus.Caption := Summary;
    If Skipped.Count > 0 Then
        ShowMessage(Summary + #13#10 + #13#10 + Skipped.Text);
    Skipped.Free;
End;

{..............................................................................}
{ Close button                                                                 }
{..............................................................................}
Procedure TFormAssemblyAutoPlacer.ButtonCloseClick(Sender: TObject);
Begin
    SaveSettings(0);
    Close;
End;

{ Sets up a layer check box from the layer found on the board }
Procedure SetupLayerCheckBox(CheckBox : TCheckBox; Layer : TLayer; Side : String);
Begin
    If Layer = 0 Then
    Begin
        CheckBox.Caption := Side + ' assembly layer not found';
        CheckBox.Checked := False;
        CheckBox.Enabled := False;
    End
    Else
    Begin
        CheckBox.Caption := Board.LayerName(Layer);
        CheckBox.Checked := True;
        CheckBox.Enabled := True;
    End;
End;

{..............................................................................}
{ Main entry point - launches the dialog. Named Run so existing menu and       }
{ toolbar commands (ProcName=Assembly_Auto_Placer.pas>Run) keep working        }
{..............................................................................}
Procedure Run;
Begin
    Board := PCBServer.GetCurrentPCBBoard;
    If Board = Nil Then
    Begin
        ShowMessage('Please open a PCB document first.');
        Exit;
    End;

    FindAssemblyLayers(0);
    If (TopAsmLayer = 0) And (BotAsmLayer = 0) Then
    Begin
        ShowMessage('This board has no Top Assembly or Bottom Assembly layer.');
        Exit;
    End;

    FormAssemblyAutoPlacer.Caption := 'Assembly Auto Placer (' + SCRIPT_REV + ')';
    FormAssemblyAutoPlacer.LabelUnits.Caption := CurrentUnitName(0);
    SetupLayerCheckBox(FormAssemblyAutoPlacer.CheckBoxTop, TopAsmLayer, 'Top');
    SetupLayerCheckBox(FormAssemblyAutoPlacer.CheckBoxBottom, BotAsmLayer, 'Bottom');
    LoadSettings(0);

    FormAssemblyAutoPlacer.ShowModal;

    // Remember the choices even when the dialog is closed with the X button
    SaveSettings(0);
End;

{..............................................................................}
