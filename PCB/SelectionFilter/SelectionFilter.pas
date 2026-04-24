// SelectionFilter.pas
// Provides per-object-type selection filter toggling via keyboard shortcuts.
// Each "Filter_*" procedure makes ONLY that object type selectable.
// Filter_AllOn / Filter_AllOff enable or disable selection of all types.

Var
    Board : IPCB_Board;

Procedure SetFilter(TargetOId : Integer);
Var
    SysOpts : IPCB_SystemOptions;
    AllTypes : Array[0..13] of Integer;
    i : Integer;
Begin
    Board := PCBServer.GetCurrentPCBBoard;
    If Board = Nil Then Exit;

    SysOpts := PCBServer.SystemOptions;
    If SysOpts = Nil Then Exit;

    AllTypes[0]  := eTrackObject;
    AllTypes[1]  := ePadObject;
    AllTypes[2]  := eViaObject;
    AllTypes[3]  := eArcObject;
    AllTypes[4]  := eTextObject;
    AllTypes[5]  := eFillObject;
    AllTypes[6]  := eConnectionObject;
    AllTypes[7]  := eComponentObject;
    AllTypes[8]  := ePolyObject;
    AllTypes[9]  := eRegionObject;
    AllTypes[10] := eComponentBodyObject;
    AllTypes[11] := eDimensionObject;
    AllTypes[12] := eCoordinateObject;
    AllTypes[13] := eRoomObject;

    If TargetOId = -1 Then
    Begin
        SysOpts.MustHoldShiftToSelect := False;
        For i := 0 To 13 Do
            SysOpts.HoldShiftToSelectObjectId(AllTypes[i]) := False;
    End
    Else
    Begin
        SysOpts.MustHoldShiftToSelect := True;
        For i := 0 To 13 Do
        Begin
            If AllTypes[i] = TargetOId Then
                SysOpts.HoldShiftToSelectObjectId(AllTypes[i]) := False
            Else
                SysOpts.HoldShiftToSelectObjectId(AllTypes[i]) := True;
        End;
    End;

    Board.ViewManager_FullUpdate;
    Client.SendMessage('PCB:Zoom', 'Action=Redraw', 255, Client.CurrentView);
End;

Procedure Filter_AllOn;
Begin
    SetFilter(-1);
End;

Procedure Filter_AllOff;
Var
    SysOpts : IPCB_SystemOptions;
    AllTypes : Array[0..13] of Integer;
    i : Integer;
Begin
    Board := PCBServer.GetCurrentPCBBoard;
    If Board = Nil Then Exit;
    SysOpts := PCBServer.SystemOptions;
    If SysOpts = Nil Then Exit;

    AllTypes[0]  := eTrackObject;
    AllTypes[1]  := ePadObject;
    AllTypes[2]  := eViaObject;
    AllTypes[3]  := eArcObject;
    AllTypes[4]  := eTextObject;
    AllTypes[5]  := eFillObject;
    AllTypes[6]  := eConnectionObject;
    AllTypes[7]  := eComponentObject;
    AllTypes[8]  := ePolyObject;
    AllTypes[9]  := eRegionObject;
    AllTypes[10] := eComponentBodyObject;
    AllTypes[11] := eDimensionObject;
    AllTypes[12] := eCoordinateObject;
    AllTypes[13] := eRoomObject;

    SysOpts.MustHoldShiftToSelect := True;
    For i := 0 To 13 Do
        SysOpts.HoldShiftToSelectObjectId(AllTypes[i]) := True;

    Board.ViewManager_FullUpdate;
    Client.SendMessage('PCB:Zoom', 'Action=Redraw', 255, Client.CurrentView);
End;

Procedure Filter_Tracks;
Begin
    SetFilter(eTrackObject);
End;

Procedure Filter_Pads;
Begin
    SetFilter(ePadObject);
End;

Procedure Filter_Vias;
Begin
    SetFilter(eViaObject);
End;

Procedure Filter_Arcs;
Begin
    SetFilter(eArcObject);
End;

Procedure Filter_Text;
Begin
    SetFilter(eTextObject);
End;

Procedure Filter_Fills;
Begin
    SetFilter(eFillObject);
End;

Procedure Filter_Connections;
Begin
    SetFilter(eConnectionObject);
End;

Procedure Filter_Components;
Begin
    SetFilter(eComponentObject);
End;

Procedure Filter_Polygons;
Begin
    SetFilter(ePolyObject);
End;

Procedure Filter_Regions;
Begin
    SetFilter(eRegionObject);
End;

Procedure Filter_ComponentBodies;
Begin
    SetFilter(eComponentBodyObject);
End;

Procedure Filter_Dimensions;
Begin
    SetFilter(eDimensionObject);
End;

Procedure Filter_Coordinates;
Begin
    SetFilter(eCoordinateObject);
End;

Procedure Filter_Rooms;
Begin
    SetFilter(eRoomObject);
End;

