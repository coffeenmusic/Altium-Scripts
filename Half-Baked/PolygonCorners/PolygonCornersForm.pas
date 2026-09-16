{..............................................................................}
{ Summary   Polygon Corner Style                                               }
{                                                                              }
{           Iterates polygon pours (and cutouts) on the current PCB and adds   }
{           an arc or a chamfer to every corner that does not already have     }
{           one. Each corner is treated on its own. A corner is skipped when:  }
{             - either adjacent outline segment is already an arc              }
{             - the edge on either side looks like an existing chamfer         }
{             - the corner is effectively straight (or folded back on itself)  }
{             - the requested size does not fit in the adjacent edges          }
{                                                                              }
{           Arc:     a fillet tangent to both edges with the entered radius.   }
{           Chamfer: a straight cut set back the entered distance along each   }
{                    edge from the corner.                                     }
{                                                                              }
{           A layer combo box limits the run to one signal layer or to all     }
{           signal layers, and a checkbox limits it to selected polygons.      }
{                                                                              }
{           The dialog choices (style, size, layer, selected-only) are non-    }
{           volatile: they are stored in PolygonCorners.ini in the Altium      }
{           application data folder and restored on the next run.              }
{                                                                              }
{           A dry run counts the corners first and asks for confirmation       }
{           before anything is modified. All changes are one undo step.        }
{                                                                              }
{ Usage:    Run the RunGUI procedure to launch the dialog                      }
{                                                                              }
{ Version:  1.0                                                                }
{ Created:  2026                                                               }
{..............................................................................}

Interface

Type
  TFormPolygonCorners = class(TForm)
    GroupBoxStyle        : TGroupBox;
    RadioButtonArc       : TRadioButton;
    RadioButtonChamfer   : TRadioButton;
    LabelSize            : TLabel;
    EditSize             : TEdit;
    LabelUnits           : TLabel;
    LabelLayer           : TLabel;
    ComboBoxLayer        : TComboBox;
    CheckBoxSelectedOnly : TCheckBox;
    Bevel1               : TBevel;
    ButtonApply          : TButton;
    ButtonClose          : TButton;
    LabelStatus          : TLabel;
    procedure ButtonApplyClick(Sender: TObject);
    procedure ButtonCloseClick(Sender: TObject);
  End;

Var
    FormPolygonCorners : TFormPolygonCorners;
    Board              : IPCB_Board;
    LayerIdList        : TList;   // TLayer ids parallel to ComboBoxLayer items (0 = all signal layers)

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
    Result := Folder + 'PolygonCorners.ini';
End;

Function CurrentUnitName(Dummy : Integer) : String;
Begin
    If Board.DisplayUnit = eImperial Then
        Result := 'mils'
    Else
        Result := 'mm';
End;

{..............................................................................}
{ Layer selection                                                              }
{..............................................................................}

{ Fills the layer combo box: All Signal Layers first, then every used signal
  layer by its board name. LayerIdList holds the matching TLayer ids }
Procedure PopulateLayerComboBox(Dummy : Integer);
Var
    I         : Integer;
    LName     : String;
Begin
    LayerIdList := TList.Create;
    FormPolygonCorners.ComboBoxLayer.Items.Clear;

    FormPolygonCorners.ComboBoxLayer.Items.Add('-- All Signal Layers --');
    LayerIdList.Add(0);

    For I := eTopLayer To eBottomLayer Do
    Begin
        If Board.LayerIsUsed[I] Then
        Begin
            LName := Board.LayerName(I);
            If LName = '' Then
                LName := Layer2String(I);
            FormPolygonCorners.ComboBoxLayer.Items.Add(LName);
            LayerIdList.Add(I);
        End;
    End;

    FormPolygonCorners.ComboBoxLayer.ItemIndex := 0;
End;

{ TLayer id of the combo box selection; 0 means all signal layers }
Function GetSelectedLayer(Dummy : Integer) : TLayer;
Var
    Idx : Integer;
Begin
    Result := 0;
    Idx := FormPolygonCorners.ComboBoxLayer.ItemIndex;
    If (Idx < 0) Or (Idx >= LayerIdList.Count) Then Exit;
    Result := LayerIdList.Items[Idx];
End;

{ Selects the combo box entry for a TLayer id, falling back to All Signal Layers }
Procedure SelectLayerById(LayerId : Integer);
Var
    Idx : Integer;
Begin
    Idx := LayerIdList.IndexOf(LayerId);
    If Idx < 0 Then Idx := 0;
    FormPolygonCorners.ComboBoxLayer.ItemIndex := Idx;
End;

{ True if the polygon is on the chosen layer (0 = any signal layer) }
Function PolygonOnLayer(Polygon : IPCB_Polygon; Layer : TLayer) : Boolean;
Begin
    If Layer = 0 Then
        Result := (Polygon.Layer >= eTopLayer) And (Polygon.Layer <= eBottomLayer)
    Else
        Result := (Polygon.Layer = Layer);
End;

Procedure LoadSettings(Dummy : Integer);
Var
    IniFile   : TIniFile;
    Path      : String;
    SavedUnit : String;
    SizeText  : String;
    SizeValue : Double;
Begin
    Path := GetSettingsFilePath(0);
    If Not FileExists(Path) Then Exit;

    IniFile := TIniFile.Create(Path);
    Try
        If UpperCase(IniFile.ReadString('Settings', 'Style', 'Arc')) = 'CHAMFER' Then
            FormPolygonCorners.RadioButtonChamfer.Checked := True
        Else
            FormPolygonCorners.RadioButtonArc.Checked := True;

        FormPolygonCorners.CheckBoxSelectedOnly.Checked :=
            (IniFile.ReadString('Settings', 'SelectedOnly', '0') = '1');

        // Layer is stored as its TLayer id; anything unknown falls back to all
        Try
            SelectLayerById(StrToInt(IniFile.ReadString('Settings', 'Layer', '0')));
        Except
            SelectLayerById(0);
        End;

        SizeText  := IniFile.ReadString('Settings', 'Size', '');
        SavedUnit := IniFile.ReadString('Settings', 'Unit', CurrentUnitName(0));
        If SizeText <> '' Then
        Begin
            // Convert the saved size if the board display unit has changed
            Try
                SizeValue := StrToFloat(SizeText);
                If (SavedUnit = 'mm') And (CurrentUnitName(0) = 'mils') Then
                    SizeValue := SizeValue / 0.0254
                Else If (SavedUnit = 'mils') And (CurrentUnitName(0) = 'mm') Then
                    SizeValue := SizeValue * 0.0254;
                FormPolygonCorners.EditSize.Text := FloatToStr(SizeValue);
            Except
                FormPolygonCorners.EditSize.Text := SizeText;
            End;
        End;
    Finally
        IniFile.Free;
    End;
End;

Procedure SaveSettings(Dummy : Integer);
Var
    IniFile : TIniFile;
Begin
    IniFile := TIniFile.Create(GetSettingsFilePath(0));
    Try
        If FormPolygonCorners.RadioButtonChamfer.Checked Then
            IniFile.WriteString('Settings', 'Style', 'Chamfer')
        Else
            IniFile.WriteString('Settings', 'Style', 'Arc');

        IniFile.WriteString('Settings', 'Size', FormPolygonCorners.EditSize.Text);
        IniFile.WriteString('Settings', 'Unit', CurrentUnitName(0));
        IniFile.WriteString('Settings', 'Layer', IntToStr(GetSelectedLayer(0)));

        If FormPolygonCorners.CheckBoxSelectedOnly.Checked Then
            IniFile.WriteString('Settings', 'SelectedOnly', '1')
        Else
            IniFile.WriteString('Settings', 'SelectedOnly', '0');
    Finally
        IniFile.Free;
    End;
End;

{..............................................................................}
{ Geometry helpers. Vertex lists hold the polygon outline in internal coords.  }
{..............................................................................}

{ Wraps an index into 0..N-1 so the outline is treated as closed }
Function Wrap(I, N : Integer) : Integer;
Begin
    Result := ((I Mod N) + N) Mod N;
End;

{ Angle in degrees normalized to 0..360 }
Function NormalizeDeg(A : Double) : Double;
Begin
    Result := A;
    While Result < 0 Do
        Result := Result + 360;
    While Result >= 360 Do
        Result := Result - 360;
End;

{ Straight-line length of edge E (vertex E to vertex E+1) }
Function EdgeLen(VxL, VyL : TStringList; E, N : Integer) : Double;
Var
    A, B   : Integer;
    dx, dy : Double;
Begin
    A := Wrap(E, N);
    B := Wrap(E + 1, N);
    dx := StrToFloat(VxL[B]) - StrToFloat(VxL[A]);
    dy := StrToFloat(VyL[B]) - StrToFloat(VyL[A]);
    Result := Sqrt(dx * dx + dy * dy);
End;

{ Signed turn angle in degrees at vertex V (positive = left turn) }
Function TurnDeg(VxL, VyL : TStringList; V, N : Integer) : Double;
Var
    P, C, Q                : Integer;
    ix, iy, ox, oy, cr, dt : Double;
Begin
    P := Wrap(V - 1, N);
    C := Wrap(V, N);
    Q := Wrap(V + 1, N);
    ix := StrToFloat(VxL[C]) - StrToFloat(VxL[P]);
    iy := StrToFloat(VyL[C]) - StrToFloat(VyL[P]);
    ox := StrToFloat(VxL[Q]) - StrToFloat(VxL[C]);
    oy := StrToFloat(VyL[Q]) - StrToFloat(VyL[C]);
    cr := ix * oy - iy * ox;
    dt := ix * ox + iy * oy;
    If (cr = 0) And (dt = 0) Then
        Result := 0
    Else
        Result := RadToDeg(ArcTan2(cr, dt));
End;

{ True if edge E looks like an existing chamfer: a short straight edge whose
  two end corners turn the same way by a moderate angle, sitting between two
  clearly longer edges }
Function IsChamferEdge(VxL, VyL : TStringList; KindL : TList; E, N : Integer) : Boolean;
Var
    tA, tB, L, Lp, Ln : Double;
Begin
    Result := False;
    If KindL.Items[Wrap(E, N)] = ePolySegmentArc Then Exit;

    tA := TurnDeg(VxL, VyL, E, N);
    tB := TurnDeg(VxL, VyL, E + 1, N);
    If tA * tB <= 0 Then Exit;                      // opposite turns, or straight
    If (Abs(tA) < 10) Or (Abs(tA) > 80) Then Exit;  // not a chamfer-like corner
    If (Abs(tB) < 10) Or (Abs(tB) > 80) Then Exit;

    L  := EdgeLen(VxL, VyL, E, N);
    Lp := EdgeLen(VxL, VyL, E - 1, N);
    Ln := EdgeLen(VxL, VyL, E + 1, N);
    Result := (L < 0.75 * Lp) And (L < 0.75 * Ln);
End;

{..............................................................................}
{ Adds the chosen corner style to every eligible corner of one polygon.        }
{ CornerStyle: 0 = arc, 1 = chamfer. Size is the radius / setback in internal  }
{ coordinates. With DryRun = True nothing is written to the polygon.           }
{ Returns the number of corners that were (or would be) changed.               }
{..............................................................................}
Function ProcessPolygon(Polygon : IPCB_Polygon; CornerStyle : Integer; Size : Double; DryRun : Boolean) : Integer;
Var
    N, I, J, P, Q, Added                        : Integer;
    KindL, NKind                                : TList;        // segment kinds only (small positives)
    VxL, VyL, CxL, CyL, RL, A1L, A2L            : TStringList;  // coords kept as text: a TList holds
    NVx, NVy, NCx, NCy, NR, NA1, NA2            : TStringList;  // pointers and overflows on negatives
    Seg                                         : TPolySegment;
    CanDo                                       : Boolean;
    vx0, vy0, inx, iny, outx, outy              : Double;
    lenIn, lenOut                               : Double;
    u1x, u1y, u2x, u2y, bx, by, bLen            : Double;
    turn, beta, halfBeta, t, cDist              : Double;
    t1x, t1y, t2x, t2y, ccx, ccy                : Double;
    a1, a2, sweep, ang1, ang2                   : Double;
Begin
    Result := 0;
    N := Polygon.PointCount;
    If N < 3 Then Exit;

    KindL := TList.Create;  NKind := TList.Create;
    VxL   := TStringList.Create;  VyL := TStringList.Create;
    CxL   := TStringList.Create;  CyL := TStringList.Create;  RL := TStringList.Create;
    A1L   := TStringList.Create;  A2L := TStringList.Create;
    NVx   := TStringList.Create;  NVy := TStringList.Create;
    NCx   := TStringList.Create;  NCy := TStringList.Create;  NR := TStringList.Create;
    NA1   := TStringList.Create;  NA2 := TStringList.Create;

    // Snapshot the existing outline (Altium closes the outline implicitly:
    // the last vertex connects back to the first)
    For I := 0 To N - 1 Do
    Begin
        KindL.Add(Polygon.Segments[I].Kind);
        VxL.Add(IntToStr(Polygon.Segments[I].vx));
        VyL.Add(IntToStr(Polygon.Segments[I].vy));
        CxL.Add(IntToStr(Round(Polygon.Segments[I].cx)));
        CyL.Add(IntToStr(Round(Polygon.Segments[I].cy)));
        RL.Add(IntToStr(Round(Polygon.Segments[I].Radius)));
        A1L.Add(FloatToStr(Polygon.Segments[I].Angle1));
        A2L.Add(FloatToStr(Polygon.Segments[I].Angle2));
    End;

    Added := 0;
    For I := 0 To N - 1 Do
    Begin
        P := Wrap(I - 1, N);
        Q := Wrap(I + 1, N);

        // Already an arc corner if either adjacent segment is an arc
        CanDo := (KindL.Items[P] <> ePolySegmentArc) And (KindL.Items[I] <> ePolySegmentArc);

        If CanDo Then
        Begin
            vx0  := StrToFloat(VxL[I]);
            vy0  := StrToFloat(VyL[I]);
            inx  := vx0 - StrToFloat(VxL[P]);
            iny  := vy0 - StrToFloat(VyL[P]);
            outx := StrToFloat(VxL[Q]) - vx0;
            outy := StrToFloat(VyL[Q]) - vy0;
            lenIn  := Sqrt(inx * inx + iny * iny);
            lenOut := Sqrt(outx * outx + outy * outy);
            If (lenIn < 1) Or (lenOut < 1) Then CanDo := False;
        End;

        If CanDo Then
        Begin
            turn := TurnDeg(VxL, VyL, I, N);
            // Straight or folded-back corners have nothing to round
            If (Abs(turn) < 2) Or (Abs(turn) > 178) Then CanDo := False;
        End;

        If CanDo Then
        Begin
            // Already chamfered if the edge on either side is a chamfer
            If IsChamferEdge(VxL, VyL, KindL, P, N) Or IsChamferEdge(VxL, VyL, KindL, I, N) Then
                CanDo := False;
        End;

        If CanDo Then
        Begin
            beta     := 180 - Abs(turn);       // angle between the two edges at the corner
            halfBeta := DegToRad(beta / 2);
            If CornerStyle = 0 Then
                t := Size / Tan(halfBeta)      // tangent distance for a fillet of radius Size
            Else
                t := Size;                     // chamfer setback along each edge
            // A corner may use at most half of each adjacent edge so the
            // corners at both ends of an edge never collide
            If (t > lenIn / 2) Or (t > lenOut / 2) Then CanDo := False;
        End;

        If Not CanDo Then
        Begin
            // Keep the vertex exactly as it was, including any arc data
            NKind.Add(KindL.Items[I]);
            NVx.Add(VxL[I]);
            NVy.Add(VyL[I]);
            NCx.Add(CxL[I]);
            NCy.Add(CyL[I]);
            NR.Add(RL[I]);
            NA1.Add(A1L[I]);
            NA2.Add(A2L[I]);
        End
        Else
        Begin
            u1x := -inx / lenIn;   u1y := -iny / lenIn;    // from corner back along incoming edge
            u2x := outx / lenOut;  u2y := outy / lenOut;   // from corner along outgoing edge
            t1x := vx0 + u1x * t;  t1y := vy0 + u1y * t;   // tangent point on incoming edge
            t2x := vx0 + u2x * t;  t2y := vy0 + u2y * t;   // tangent point on outgoing edge

            If CornerStyle = 1 Then
            Begin
                // Chamfer: straight segment from T1 to T2
                NKind.Add(ePolySegmentLine);
                NVx.Add(IntToStr(Round(t1x)));  NVy.Add(IntToStr(Round(t1y)));
                NCx.Add('0');  NCy.Add('0');  NR.Add('0');
                NA1.Add('0');  NA2.Add('0');
            End
            Else
            Begin
                // Arc: centre lies on the corner bisector, Size / sin(beta/2)
                // from the vertex, so the arc is tangent to both edges
                bx := u1x + u2x;
                by := u1y + u2y;
                bLen := Sqrt(bx * bx + by * by);
                cDist := Size / Sin(halfBeta);
                ccx := vx0 + (bx / bLen) * cDist;
                ccy := vy0 + (by / bLen) * cDist;

                a1 := NormalizeDeg(RadToDeg(ArcTan2(t1y - ccy, t1x - ccx)));
                a2 := NormalizeDeg(RadToDeg(ArcTan2(t2y - ccy, t2x - ccx)));

                // Altium draws polygon arcs counter-clockwise from Angle1 to
                // Angle2; the fillet is always the short way round
                sweep := NormalizeDeg(a2 - a1);
                If sweep <= 180 Then
                Begin
                    ang1 := a1;  ang2 := a2;
                End
                Else
                Begin
                    ang1 := a2;  ang2 := a1;
                End;

                NKind.Add(ePolySegmentArc);
                NVx.Add(IntToStr(Round(t1x)));  NVy.Add(IntToStr(Round(t1y)));
                NCx.Add(IntToStr(Round(ccx)));  NCy.Add(IntToStr(Round(ccy)));  NR.Add(IntToStr(Round(Size)));
                NA1.Add(FloatToStr(ang1));  NA2.Add(FloatToStr(ang2));
            End;

            // The outline continues from T2 as a normal line segment
            NKind.Add(ePolySegmentLine);
            NVx.Add(IntToStr(Round(t2x)));  NVy.Add(IntToStr(Round(t2y)));
            NCx.Add('0');  NCy.Add('0');  NR.Add('0');
            NA1.Add('0');  NA2.Add('0');

            Inc(Added);
        End;
    End;

    If (Added > 0) And (Not DryRun) Then
    Begin
        Polygon.PointCount := NKind.Count;
        For J := 0 To NKind.Count - 1 Do
        Begin
            Seg := TPolySegment;
            Seg.Kind   := NKind.Items[J];
            Seg.vx     := StrToInt(NVx[J]);
            Seg.vy     := StrToInt(NVy[J]);
            Seg.cx     := StrToInt(NCx[J]);
            Seg.cy     := StrToInt(NCy[J]);
            Seg.Radius := StrToInt(NR[J]);
            Seg.Angle1 := StrToFloat(NA1[J]);
            Seg.Angle2 := StrToFloat(NA2[J]);
            Polygon.Segments[J] := Seg;
        End;
    End;

    VxL.Free;  VyL.Free;  KindL.Free;  CxL.Free;  CyL.Free;  RL.Free;
    A1L.Free;  A2L.Free;
    NKind.Free;  NVx.Free;  NVy.Free;  NCx.Free;  NCy.Free;  NR.Free;
    NA1.Free;  NA2.Free;

    Result := Added;
End;

{..............................................................................}
{ Apply button: dry run, confirm, then modify polygons                         }
{..............................................................................}
Procedure TFormPolygonCorners.ButtonApplyClick(Sender: TObject);
Var
    Iterator     : IPCB_BoardIterator;
    Polygon      : IPCB_Polygon;
    PolyList     : TInterfaceList;
    Modified     : TInterfaceList;
    I            : Integer;
    CornerStyle        : Integer;
    Corners      : Integer;
    PolyCount    : Integer;
    TotalCorners : Integer;
    SizeValue    : Double;
    SizeCoord    : Double;
    SelectedOnly : Boolean;
    SelectedLayer : TLayer;
    LayerText    : String;
    StyleName    : String;
    RepourMode   : Integer;
Begin
    If Board = Nil Then Exit;

    // Parse and validate the size
    Try
        SizeValue := StrToFloat(FormPolygonCorners.EditSize.Text);
    Except
        ShowMessage('Please enter a valid size (e.g. 20).');
        Exit;
    End;
    If SizeValue <= 0 Then
    Begin
        ShowMessage('Size must be greater than zero.');
        Exit;
    End;

    If Board.DisplayUnit = eImperial Then
        SizeCoord := MilsToCoord(SizeValue)
    Else
        SizeCoord := MMsToCoord(SizeValue);

    If FormPolygonCorners.RadioButtonChamfer.Checked Then
    Begin
        CornerStyle := 1;
        StyleName := 'chamfer';
    End
    Else
    Begin
        CornerStyle := 0;
        StyleName := 'arc';
    End;
    SelectedOnly  := FormPolygonCorners.CheckBoxSelectedOnly.Checked;
    SelectedLayer := GetSelectedLayer(0);
    If SelectedLayer = 0 Then
        LayerText := 'all signal layers'
    Else
        LayerText := FormPolygonCorners.ComboBoxLayer.Text;

    SaveSettings(0);

    // Collect the polygons to look at
    PolyList := TInterfaceList.Create;
    Iterator := Board.BoardIterator_Create;
    Iterator.AddFilter_ObjectSet(MkSet(ePolyObject));
    Iterator.AddFilter_IPCB_LayerSet(LayerSet.AllLayers);
    Iterator.AddFilter_Method(eProcessAll);

    Polygon := Iterator.FirstPCBObject;
    While Polygon <> Nil Do
    Begin
        If ((Not SelectedOnly) Or Polygon.Selected) And PolygonOnLayer(Polygon, SelectedLayer) Then
            PolyList.Add(Polygon);
        Polygon := Iterator.NextPCBObject;
    End;
    Board.BoardIterator_Destroy(Iterator);

    If PolyList.Count = 0 Then
    Begin
        FormPolygonCorners.LabelStatus.Caption := 'No polygons to process on ' + LayerText + '.';
        PolyList.Free;
        Exit;
    End;

    // Dry run so the user can confirm the scope before anything changes
    TotalCorners := 0;
    PolyCount := 0;
    For I := 0 To PolyList.Count - 1 Do
    Begin
        Polygon := PolyList.Items[I];
        Corners := ProcessPolygon(Polygon, CornerStyle, SizeCoord, True);
        If Corners > 0 Then Inc(PolyCount);
        TotalCorners := TotalCorners + Corners;
    End;

    If TotalCorners = 0 Then
    Begin
        FormPolygonCorners.LabelStatus.Caption :=
            'No corners need changing in ' + IntToStr(PolyList.Count) + ' polygon(s).';
        PolyList.Free;
        Exit;
    End;

    If Not ConfirmNoYes('Add ' + StyleName + 's to ' + IntToStr(TotalCorners) + ' corner(s) on ' +
                        IntToStr(PolyCount) + ' of ' + IntToStr(PolyList.Count) + ' polygon(s) on ' +
                        LayerText + '?' + #13#10 + #13#10 +
                        'Modified polygons will be repoured. Undo with Ctrl+Z.') Then
    Begin
        FormPolygonCorners.LabelStatus.Caption := 'Cancelled.';
        PolyList.Free;
        Exit;
    End;

    // Apply. Force repour so Altium does not ask once per polygon.
    Modified := TInterfaceList.Create;
    RepourMode := PCBServer.SystemOptions.PolygonRepour;
    PCBServer.SystemOptions.PolygonRepour := eAlwaysRepour;
    Try
        PCBServer.PreProcess;
        For I := 0 To PolyList.Count - 1 Do
        Begin
            Polygon := PolyList.Items[I];
            PCBServer.SendMessageToRobots(Polygon.I_ObjectAddress, c_Broadcast, PCBM_BeginModify, c_NoEventData);
            Corners := ProcessPolygon(Polygon, CornerStyle, SizeCoord, False);
            PCBServer.SendMessageToRobots(Polygon.I_ObjectAddress, c_Broadcast, PCBM_EndModify, c_NoEventData);
            If Corners > 0 Then Modified.Add(Polygon);
        End;
    Finally
        PCBServer.PostProcess;
        PCBServer.SystemOptions.PolygonRepour := RepourMode;
    End;

    // Repour the polygons whose outline changed
    For I := 0 To Modified.Count - 1 Do
    Begin
        Polygon := Modified.Items[I];
        Polygon.Rebuild;
    End;

    Board.ViewManager_FullUpdate;
    Client.SendMessage('PCB:Zoom', 'Action=Redraw', 255, Client.CurrentView);

    FormPolygonCorners.LabelStatus.Caption :=
        'Added ' + IntToStr(TotalCorners) + ' ' + StyleName + '(s) on ' +
        IntToStr(Modified.Count) + ' polygon(s).';

    Modified.Free;
    PolyList.Free;
End;

{..............................................................................}
{ Close button                                                                 }
{..............................................................................}
Procedure TFormPolygonCorners.ButtonCloseClick(Sender: TObject);
Begin
    SaveSettings(0);
    Close;
End;

{..............................................................................}
{ Main entry point - launches the dialog                                       }
{..............................................................................}
Procedure RunGUI;
Begin
    Board := PCBServer.GetCurrentPCBBoard;
    If Board = Nil Then
    Begin
        ShowMessage('Please open a PCB document first.');
        Exit;
    End;

    FormPolygonCorners.LabelUnits.Caption := CurrentUnitName(0);
    PopulateLayerComboBox(0);
    LoadSettings(0);

    FormPolygonCorners.ShowModal;

    // Remember the choices even when the dialog is closed with the X button
    SaveSettings(0);

    If LayerIdList <> Nil Then
        LayerIdList.Free;
End;

{..............................................................................}
