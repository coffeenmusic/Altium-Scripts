{..............................................................................}
{ Summary   Assembly Auto Placer                                               }
{                                                                              }
{           Rotates, resizes and places the component designators on the       }
{           Top Assembly and Bottom Assembly layers so that each one sits      }
{           inside its component's assembly outline:                           }
{             - The text runs along the outline's longer side, at the part's   }
{               angle. Horizontal text has its bottom facing down. Vertical    }
{               text has its bottom facing left and its top facing right.      }
{               Slanted text reads whichever of those two ways is nearer.      }
{               Bottom assembly text is mirrored, so it is oriented as seen    }
{               from the bottom of the board.                                  }
{             - The text is made as large as fits inside the outline with the  }
{               requested padding, clear of everything else drawn inside it   }
{               (pin 1 marks, cathode bands, notches, keys, notes).            }
{             - Text in Frame mode is switched to String mode.                 }
{                                                                              }
{           The outline is the footprint's geometry on the assembly layer.     }
{           Connected primitives are grouped, and groups much smaller than     }
{           the body outline (pin 1 dots and arrows) are left out of it, so    }
{           a mark outside the body does not shift the text. Round outlines    }
{           are fitted as circles. The text is centred unless something        }
{           inside the outline is in the way; then the spot that allows the    }
{           largest text is searched for.                                      }
{                                                                              }
{           The assembly layers are the mechanical layers named like "Top      }
{           Assembly" and "Bottom Assembly". Each layer is processed on its    }
{           own; bottom assembly text is treated as mirrored. The              }
{           dialog choices are stored in AssemblyAutoPlacer.ini in the Altium  }
{           application data folder. All changes are one undo step.            }
{                                                                              }
{ Usage:    Run the Run procedure to launch the dialog                         }
{                                                                              }
{ Version:  3.0                                                                }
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
    SCRIPT_REV      = 'rev 3';
    STROKE_RATIO    = 0.125; // stroke font line width as a fraction of text height
    MARKER_FRACTION = 0.3;   // outline groups smaller than this fraction of the largest are marks
    JOIN_TOL        = 0.5;   // mils: line ends this close belong to the same outline group
    SQUARE_TOL      = 0.01;  // sides within 1% count as square; square outlines get horizontal text
    CENTRE_KEEP     = 0.97;  // keep the text centred if things inside the outline cost it under 3% of its size
    SEARCH_GRID     = 16;    // spots tried across the outline (per side) when the centre is blocked
    ARC_STEP        = 15;    // degrees per straight piece when an arc is an obstacle

Var
    FormAssemblyAutoPlacer : TFormAssemblyAutoPlacer;
    Board       : IPCB_Board;
    TopAsmLayer : TLayer;   // 0 when the board has no top assembly layer
    BotAsmLayer : TLayer;

    // Primitives of the component being processed, on the assembly layer.
    // Values are mils stored as text: variant integer coordinates overflow
    // when multiplied.
    //   'T' track: V1..V4 = x1, y1, x2, y2
    //   'A' arc:   V1..V5 = centre x, centre y, radius, start angle, sweep
    //   'B' box:   V1..V4 = left, bottom, right, top (fills and regions)
    //   'X' text:  V1..V4 = left, bottom, right, top (other text, never outline)
    PrimKind  : TStringList;
    PrimV1, PrimV2, PrimV3, PrimV4, PrimV5 : TStringList;
    PrimWidth : TStringList;
    PrimEndX0, PrimEndY0, PrimEndX1, PrimEndY1 : TStringList;  // line ends, tracks and open arcs
    PrimGroup : TStringList;  // group root of each primitive
    PrimKeep  : TStringList;  // '1' when the primitive is part of the body outline

    // Everything the text must keep clear of, as straight pieces in the
    // outline frame (mils): outline, marks, bands, edges of other text.
    // Boxes that are not outline are also kept in board coordinates so that a
    // text centre inside one is refused
    ObsX0, ObsY0, ObsX1, ObsY1 : TStringList;
    ObsClear   : TStringList;  // half the line width
    ObsOutline : TStringList;  // '1' for pieces of the body outline
    ObsBoxL, ObsBoxB, ObsBoxR, ObsBoxT : TStringList;

    // Results of the helpers below (DelphiScript functions return one value)
    BoxX1, BoxY1, BoxX2, BoxY2     : Double;  // bounding box in a rotated frame, mils
    TextX1, TextY1, TextX2, TextY2 : Double;  // text bounding box, mils
    FrameX, FrameY, WorldX, WorldY : Double;  // results of ToFrame and ToWorld
    OutlineIsCircle : Boolean;
    OutlineCX, OutlineCY : Double;            // outline centre, mils
    OutlineAngle    : Double;                 // angle of the outline frame's x axis, degrees
    OutlineHalfA    : Double;                 // half size along the frame x axis, inside edge, mils
    OutlineHalfB    : Double;                 // half size along the frame y axis, inside edge, mils
    OutlineRadius   : Double;                 // inside radius of a round outline, mils
    TextHalfA       : Double;                 // text half size along the frame x axis, mils
    TextHalfB       : Double;                 // text half size along the frame y axis, mils
    TextPad         : Double;                 // clearance around the text, mils
    BestX, BestY    : Double;                 // chosen text centre in the outline frame, mils
    BestScale       : Double;                 // how much the text can grow there
    BestDist        : Double;                 // distance of that centre from the outline centre
    MaxScale        : Double;                 // largest growth found anywhere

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
{ Small helpers                                                                }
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

{..............................................................................}
{ Primitive lists                                                              }
{..............................................................................}

Procedure CreatePrimLists(Dummy : Integer);
Begin
    PrimKind   := TStringList.Create;
    PrimV1     := TStringList.Create;
    PrimV2     := TStringList.Create;
    PrimV3     := TStringList.Create;
    PrimV4     := TStringList.Create;
    PrimV5     := TStringList.Create;
    PrimWidth  := TStringList.Create;
    PrimEndX0  := TStringList.Create;
    PrimEndY0  := TStringList.Create;
    PrimEndX1  := TStringList.Create;
    PrimEndY1  := TStringList.Create;
    PrimGroup  := TStringList.Create;
    PrimKeep   := TStringList.Create;
    ObsX0      := TStringList.Create;
    ObsY0      := TStringList.Create;
    ObsX1      := TStringList.Create;
    ObsY1      := TStringList.Create;
    ObsClear   := TStringList.Create;
    ObsOutline := TStringList.Create;
    ObsBoxL    := TStringList.Create;
    ObsBoxB    := TStringList.Create;
    ObsBoxR    := TStringList.Create;
    ObsBoxT    := TStringList.Create;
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

Procedure ClearObstacles(Dummy : Integer);
Begin
    ObsX0.Clear;
    ObsY0.Clear;
    ObsX1.Clear;
    ObsY1.Clear;
    ObsClear.Clear;
    ObsOutline.Clear;
    ObsBoxL.Clear;
    ObsBoxB.Clear;
    ObsBoxR.Clear;
    ObsBoxT.Clear;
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
    ObsX0.Free;
    ObsY0.Free;
    ObsX1.Free;
    ObsY1.Free;
    ObsClear.Free;
    ObsOutline.Free;
    ObsBoxL.Free;
    ObsBoxB.Free;
    ObsBoxR.Free;
    ObsBoxT.Free;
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

{ Stores another text on the layer (a pin 1 label, a note) as a box the
  designator must keep clear of. It is never part of the outline }
Procedure AddTextObstacle(Txt : IPCB_Text);
Var
    Rect : TCoordRect;
Begin
    Rect := Txt.BoundingRectangle;
    AddPrim('X', Rect.Left / 10000, Rect.Bottom / 10000, Rect.Right / 10000, Rect.Top / 10000, 0,
            0, 0, 0, 0, 0);
End;

{..............................................................................}
{ Outline                                                                      }
{..............................................................................}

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
    Else If (Kind = 'B') Or (Kind = 'X') Then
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
  marks and the like. Other text is never outline }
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
        If (StrToInt(PrimGroup.Strings[I]) = I) And (PrimKind.Strings[I] <> 'X') Then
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
        If (PrimKind.Strings[I] <> 'X') And
           (ListFloat(GroupSize, StrToInt(PrimGroup.Strings[I])) >= MARKER_FRACTION * Biggest) Then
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
    I, N, K, First, Kept : Integer;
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

    Kept := 0;
    For I := 0 To N - 1 Do
        If PrimKeep.Strings[I] = '1' Then Inc(Kept);
    If Kept = 0 Then Exit;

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
        OutlineAngle  := 0;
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
{ Obstacles                                                                    }
{..............................................................................}

{ Board point (mils) to the outline frame: origin at the outline centre, x
  axis along OutlineAngle. Result in FrameX, FrameY }
Procedure ToFrame(X, Y : Double);
Var
    C, S, DX, DY : Double;
Begin
    C := Cos(Radians(OutlineAngle));
    S := Sin(Radians(OutlineAngle));
    DX := X - OutlineCX;
    DY := Y - OutlineCY;
    FrameX := DX * C + DY * S;
    FrameY := DY * C - DX * S;
End;

{ Outline frame point back to the board. Result in WorldX, WorldY }
Procedure ToWorld(X, Y : Double);
Var
    C, S : Double;
Begin
    C := Cos(Radians(OutlineAngle));
    S := Sin(Radians(OutlineAngle));
    WorldX := OutlineCX + X * C - Y * S;
    WorldY := OutlineCY + X * S + Y * C;
End;

{ Adds a straight piece (board coordinates, mils) to the obstacles }
Procedure AddObstacle(X0, Y0, X1, Y1, Gap : Double; IsOutline : Boolean);
Var
    FX0, FY0 : Double;
Begin
    ToFrame(X0, Y0);
    FX0 := FrameX;
    FY0 := FrameY;
    ToFrame(X1, Y1);
    ObsX0.Add(FloatToStr(FX0));
    ObsY0.Add(FloatToStr(FY0));
    ObsX1.Add(FloatToStr(FrameX));
    ObsY1.Add(FloatToStr(FrameY));
    ObsClear.Add(FloatToStr(Gap));
    If IsOutline Then ObsOutline.Add('1') Else ObsOutline.Add('0');
End;

{ Turns every primitive on the layer into obstacle pieces in the outline
  frame. Arcs become straight pieces of at most ARC_STEP degrees }
Procedure BuildObstacles(Dummy : Integer);
Var
    I, K, Pieces : Integer;
    IsOutline : Boolean;
    Kind : String;
    CX, CY, R, StartA, Sweep, A0, A1, HalfW : Double;
    BL, BB, BR, BT : Double;
Begin
    ClearObstacles(0);
    For I := 0 To PrimKind.Count - 1 Do
    Begin
        Kind := PrimKind.Strings[I];
        IsOutline := (PrimKeep.Strings[I] = '1');
        HalfW := ListFloat(PrimWidth, I) / 2;
        If Kind = 'T' Then
            AddObstacle(ListFloat(PrimV1, I), ListFloat(PrimV2, I), ListFloat(PrimV3, I), ListFloat(PrimV4, I),
                        HalfW, IsOutline)
        Else If Kind = 'A' Then
        Begin
            CX     := ListFloat(PrimV1, I);
            CY     := ListFloat(PrimV2, I);
            R      := ListFloat(PrimV3, I);
            StartA := ListFloat(PrimV4, I);
            Sweep  := ListFloat(PrimV5, I);
            Pieces := Trunc(Sweep / ARC_STEP) + 1;
            For K := 0 To Pieces - 1 Do
            Begin
                A0 := StartA + Sweep * K / Pieces;
                A1 := StartA + Sweep * (K + 1) / Pieces;
                AddObstacle(CX + R * Cos(Radians(A0)), CY + R * Sin(Radians(A0)),
                            CX + R * Cos(Radians(A1)), CY + R * Sin(Radians(A1)), HalfW, IsOutline);
            End;
        End
        Else
        Begin
            BL := ListFloat(PrimV1, I);
            BB := ListFloat(PrimV2, I);
            BR := ListFloat(PrimV3, I);
            BT := ListFloat(PrimV4, I);
            AddObstacle(BL, BB, BR, BB, 0, IsOutline);
            AddObstacle(BR, BB, BR, BT, 0, IsOutline);
            AddObstacle(BR, BT, BL, BT, 0, IsOutline);
            AddObstacle(BL, BT, BL, BB, 0, IsOutline);
            // A filled mark or another text: the text may not sit inside it
            If Not IsOutline Then
            Begin
                ObsBoxL.Add(FloatToStr(BL));
                ObsBoxB.Add(FloatToStr(BB));
                ObsBoxR.Add(FloatToStr(BR));
                ObsBoxT.Add(FloatToStr(BT));
            End;
        End;
    End;
End;

{ Smallest growth factor at which the text box, centred at CX, CY in the
  outline frame, comes within Gap mils of the piece X0,Y0-X1,Y1. At factor F
  the box reaches TextHalfA * F along x and TextHalfB * F along y. Along the
  piece that distance is piecewise linear, so its minimum is at one of the
  break points tried here: the ends, where x or y crosses the centre, and
  where the x and y limits are reached together }
Function SegTouch(X0, Y0, X1, Y1, CX, CY, Gap : Double) : Double;
Var
    DX, DY, VX, VY, S, Den, F : Double;
    K, SX, SY : Integer;
Begin
    DX := X0 - CX;
    DY := Y0 - CY;
    VX := X1 - X0;
    VY := Y1 - Y0;
    Result := 1E12;
    For K := 0 To 7 Do
    Begin
        S := -1;
        If K = 0 Then
            S := 0
        Else If K = 1 Then
            S := 1
        Else If K = 2 Then
        Begin
            If VX <> 0 Then S := -DX / VX;
        End
        Else If K = 3 Then
        Begin
            If VY <> 0 Then S := -DY / VY;
        End
        Else
        Begin
            If (K = 4) Or (K = 5) Then SX := 1 Else SX := -1;
            If (K = 4) Or (K = 6) Then SY := 1 Else SY := -1;
            Den := SX * VX * TextHalfB - SY * VY * TextHalfA;
            If Den <> 0 Then
                S := (SY * DY * TextHalfA - SX * DX * TextHalfB + Gap * (TextHalfB - TextHalfA)) / Den;
        End;
        If (S >= 0) And (S <= 1) Then
        Begin
            F := MaxF((Abs(DX + S * VX) - Gap) / TextHalfA, (Abs(DY + S * VY) - Gap) / TextHalfB);
            If F < Result Then Result := F;
        End;
    End;
End;

{ Largest growth factor for a text box centred at CX, CY (outline frame): it
  must stay inside the outline less the padding and keep the padding clear of
  every obstacle. 0 when nothing fits there }
Function ScaleAt(CX, CY : Double) : Double;
Var
    I : Integer;
    P, Q, R, F : Double;
Begin
    Result := 0;
    If OutlineIsCircle Then
    Begin
        // Box corner on the circle: (|CX| + a F)^2 + (|CY| + b F)^2 = R^2
        R := OutlineRadius - TextPad;
        If R <= 0 Then Exit;
        P := Abs(CX) * TextHalfA + Abs(CY) * TextHalfB;
        Q := TextHalfA * TextHalfA + TextHalfB * TextHalfB;
        F := P * P - Q * (CX * CX + CY * CY - R * R);
        If F < 0 Then Exit;
        F := (Sqrt(F) - P) / Q;
    End
    Else
        F := MinF((OutlineHalfA - TextPad - Abs(CX)) / TextHalfA,
                  (OutlineHalfB - TextPad - Abs(CY)) / TextHalfB);
    If F <= 0 Then Exit;

    // Not on top of another text or a filled mark
    ToWorld(CX, CY);
    For I := 0 To ObsBoxL.Count - 1 Do
        If (WorldX > ListFloat(ObsBoxL, I) - TextPad) And (WorldX < ListFloat(ObsBoxR, I) + TextPad) And
           (WorldY > ListFloat(ObsBoxB, I) - TextPad) And (WorldY < ListFloat(ObsBoxT, I) + TextPad) Then
            Exit;

    // A round outline is already covered exactly by the circle above; only
    // things drawn inside it are obstacles
    For I := 0 To ObsX0.Count - 1 Do
    Begin
        If OutlineIsCircle Then
            If ObsOutline.Strings[I] = '1' Then Continue;
        F := MinF(F, SegTouch(ListFloat(ObsX0, I), ListFloat(ObsY0, I), ListFloat(ObsX1, I), ListFloat(ObsY1, I),
                             CX, CY, TextPad + ListFloat(ObsClear, I)));
        If F <= 0 Then Exit;
    End;
    Result := F;
End;

{ True when a ray from CX, CY (outline frame) in direction Dir (0 +x, 1 -x,
  2 +y, 3 -y) crosses a piece of the body outline }
Function RayHits(CX, CY : Double; Dir : Integer) : Boolean;
Var
    I : Integer;
    X0, Y0, X1, Y1, P : Double;
Begin
    Result := True;
    For I := 0 To ObsX0.Count - 1 Do
    Begin
        If ObsOutline.Strings[I] <> '1' Then Continue;
        X0 := ListFloat(ObsX0, I);
        Y0 := ListFloat(ObsY0, I);
        X1 := ListFloat(ObsX1, I);
        Y1 := ListFloat(ObsY1, I);
        If Dir < 2 Then
        Begin
            If (Y0 <> Y1) And ((Y0 - CY) * (Y1 - CY) <= 0) Then
            Begin
                P := X0 + (CY - Y0) * (X1 - X0) / (Y1 - Y0);
                If ((Dir = 0) And (P > CX)) Or ((Dir = 1) And (P < CX)) Then Exit;
            End;
        End
        Else
        Begin
            If (X0 <> X1) And ((X0 - CX) * (X1 - CX) <= 0) Then
            Begin
                P := Y0 + (CX - X0) * (Y1 - Y0) / (X1 - X0);
                If ((Dir = 2) And (P > CY)) Or ((Dir = 3) And (P < CY)) Then Exit;
            End;
        End;
    End;
    Result := False;
End;

{ True when CX, CY is inside the body outline: outline in all four directions
  (AllSides), or on both sides along one axis for outlines that are not closed }
Function Enclosed(CX, CY : Double; AllSides : Boolean) : Boolean;
Var
    AlongX, AlongY : Boolean;
Begin
    AlongX := RayHits(CX, CY, 0) And RayHits(CX, CY, 1);
    AlongY := RayHits(CX, CY, 2) And RayHits(CX, CY, 3);
    If AllSides Then
        Result := AlongX And AlongY
    Else
        Result := AlongX Or AlongY;
End;

{ Tries a text centre and keeps it when it lets the text grow more, or nearly
  as much (within 1%) and it is closer to the outline centre }
Procedure ConsiderSpot(CX, CY : Double; AllSides : Boolean);
Var
    F, D : Double;
Begin
    If Not OutlineIsCircle Then
        If Not Enclosed(CX, CY, AllSides) Then Exit;
    F := ScaleAt(CX, CY);
    If F <= 0 Then Exit;
    D := Sqrt(CX * CX + CY * CY);
    If F > MaxScale Then MaxScale := F;
    If (F >= MaxScale * 0.99) And ((BestScale < MaxScale * 0.99) Or (D < BestDist)) Then
    Begin
        BestX := CX;
        BestY := CY;
        BestScale := F;
        BestDist := D;
    End;
End;

{ Finds where the text goes (BestX, BestY in the outline frame) and how much
  it can grow there (BestScale). The text stays centred unless something
  inside the outline would cost it more than 3% of its size; then a grid of
  spots across the outline is tried and the best one refined }
Procedure FindTextSpot(Dummy : Integer);
Var
    Centred, LimitA, LimitB, StepA, StepB, X0, Y0 : Double;
    I, J, Pass, Rnd : Integer;
    AllSides : Boolean;
Begin
    If OutlineIsCircle Then
        Centred := (OutlineRadius - TextPad) / Sqrt(TextHalfA * TextHalfA + TextHalfB * TextHalfB)
    Else
        Centred := MinF((OutlineHalfA - TextPad) / TextHalfA, (OutlineHalfB - TextPad) / TextHalfB);

    BestX := 0;
    BestY := 0;
    BestDist := 0;
    BestScale := ScaleAt(0, 0);
    MaxScale := BestScale;
    If BestScale >= Centred * CENTRE_KEEP Then Exit;

    If OutlineIsCircle Then
    Begin
        LimitA := OutlineRadius;
        LimitB := OutlineRadius;
    End
    Else
    Begin
        LimitA := OutlineHalfA;
        LimitB := OutlineHalfB;
    End;
    StepA := 2 * LimitA / SEARCH_GRID;
    StepB := 2 * LimitB / SEARCH_GRID;

    // Spots inside the outline in all four directions first. Outlines that
    // are not closed (e.g. two parallel lines) only enclose along one axis
    AllSides := True;
    For Pass := 0 To 1 Do
    Begin
        If (Pass = 1) And (BestScale > 0) Then Continue;
        AllSides := (Pass = 0);
        For I := 0 To SEARCH_GRID - 1 Do
            For J := 0 To SEARCH_GRID - 1 Do
                ConsiderSpot(-LimitA + (I + 0.5) * StepA, -LimitB + (J + 0.5) * StepB, AllSides);
    End;

    For Rnd := 1 To 4 Do
    Begin
        StepA := StepA / 2;
        StepB := StepB / 2;
        X0 := BestX;
        Y0 := BestY;
        For I := -2 To 2 Do
            For J := -2 To 2 Do
                ConsiderSpot(X0 + I * StepA, Y0 + J * StepB, AllSides);
    End;

    // Nothing clears the obstacles: fall back to the centred fit
    If BestScale <= 0 Then
    Begin
        BestX := 0;
        BestY := 0;
        BestScale := Centred;
    End;
End;

{..............................................................................}
{ Designator placement                                                         }
{..............................................................................}

{ True when the text runs along the outline frame's x axis: the longer side,
  or either side of a square or round outline }
Function TextAlongFrameX(Dummy : Integer) : Boolean;
Begin
    Result := True;
    If OutlineIsCircle Then Exit;
    Result := Not (OutlineHalfB > OutlineHalfA * (1 + SQUARE_TOL));
End;

{ Text rotation that lays the text along the direction Phi (degrees) and
  reads the agreed way: horizontal text left to right, vertical text with its
  bottom to the left, slanted text whichever of the two is nearer. Mirrored
  (bottom side) text is worked out as seen from the bottom of the board,
  where left and right swap }
Function TextRotation(Phi : Double; Mirrored : Boolean) : Double;
Begin
    If Mirrored Then Phi := 180 - Phi;
    Phi := NormalizeDeg(Phi);
    If Phi >= 180 Then Phi := Phi - 180;
    If (Phi < 0.01) Or (Phi > 179.99) Then
        Result := 0
    Else If Phi < 89.99 Then
        Result := Phi
    Else
        Result := Phi + 180;
    If Mirrored Then Result := NormalizeDeg(360 - Result);
End;

{ Padding in mils: a percentage of the outline's smaller side }
Function OutlinePadding(PadPercent : Double) : Double;
Begin
    If OutlineIsCircle Then
        Result := 2 * OutlineRadius * PadPercent / 100
    Else
        Result := 2 * MinF(OutlineHalfA, OutlineHalfB) * PadPercent / 100;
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

{ Rotates, sizes and places one designator inside the analysed outline.
  Mirrored is True on the bottom assembly layer. MaxHeight is in internal
  units, 0 for no limit }
Procedure PlaceDesignator(Comp : IPCB_Component; Txt : IPCB_Text; Mirrored : Boolean; PadPercent, MaxHeight : Double);
Var
    Scale, Height, Phi : Double;
    AlongX : Boolean;
    Pass : Integer;
Begin
    TextPad := OutlinePadding(PadPercent);
    AlongX := TextAlongFrameX(0);
    If AlongX Then
        Phi := OutlineAngle
    Else
        Phi := OutlineAngle + 90;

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

    // Size the text unrotated, where its box is its own length and height.
    // The box grows in proportion to the height, so one measurement gives the
    // size; the second pass trims any overshoot from rounding
    Txt.Rotation := 0;
    SetTextHeight(Txt, Txt.Size);
    For Pass := 1 To 2 Do
    Begin
        MeasureText(Txt);
        If AlongX Then
        Begin
            TextHalfA := (TextX2 - TextX1) / 2;
            TextHalfB := (TextY2 - TextY1) / 2;
        End
        Else
        Begin
            TextHalfA := (TextY2 - TextY1) / 2;
            TextHalfB := (TextX2 - TextX1) / 2;
        End;
        If Pass = 1 Then
        Begin
            FindTextSpot(0);
            Scale := BestScale;
        End
        Else
            Scale := ScaleAt(BestX, BestY);
        If (Pass = 1) Or ((Scale > 0) And (Scale < 1)) Then
        Begin
            Height := Txt.Size * Scale;
            If (MaxHeight > 0) And (Height > MaxHeight) Then
                Height := MaxHeight;
            Height := Trunc(Height / 1000) * 1000;  // round down to 0.1 mil
            If Height < 1000 Then Height := 1000;
            SetTextHeight(Txt, Height);
        End;
    End;

    Txt.Rotation := TextRotation(Phi, Mirrored);
    Txt.SetState_XSizeYSize;

    // Move the text's centre to the chosen spot
    MeasureText(Txt);
    ToWorld(BestX, BestY);
    Txt.MoveByXY(Round((WorldX - (TextX1 + TextX2) / 2) * 10000),
                 Round((WorldY - (TextY1 + TextY2) / 2) * 10000));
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
                    If Not Txt.IsHidden Then
                    Begin
                        If IsDesignatorText(Txt) Then
                            Texts.Add(Txt)
                        Else
                            AddTextObstacle(Txt);
                    End;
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
        BuildObstacles(0);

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
