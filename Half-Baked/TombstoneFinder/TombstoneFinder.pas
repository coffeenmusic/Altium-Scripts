Interface

Type
  TFormTombstone = class(TForm)
    StringGrid     : TStringGrid;
    btnClose       : TButton;
    btnRun         : TButton;
    btnHide        : TButton;
    cbLayer        : TComboBox;
    txtHideSeconds : TEdit;
    lblLayer       : TLabel;
    lblInfo        : TLabel;
    lblHint        : TLabel;
    lblSeconds     : TLabel;
    procedure StringGridDblClick(Sender: TObject);
    procedure btnCloseClick(Sender: TObject);
    procedure btnRunClick(Sender: TObject);
    procedure btnHideClick(Sender: TObject);
  End;

Var
    FormTombstone  : TFormTombstone;
    GlbBoard       : IPCB_Board;
    GlbZoomRow     : Integer;
    GlbPrevDes     : String;
    GlbHideSeconds : Integer;

Implementation

function Is_Same_Side(Obj1: IPCB_ObjectClass, Obj2: IPCB_ObjectClass): Boolean;
var
   Layer1, Layer2 : Integer;
begin
    Layer1 := Obj1.Layer; Layer2 := Obj2.Layer;
    if Obj1.ObjectId = eComponentBodyObject then Layer1 := Obj1.Component.Layer;
    if Obj2.ObjectId = eComponentBodyObject then Layer2 := Obj2.Component.Layer;

    if (Layer1 = eTopLayer) or (Layer1 = eTopOverlay) then
    begin
        if (Layer2 <> eBottomLayer) and (Layer2 <> eBottomOverlay) then
        begin
              result := True; Exit;
        end;
    end
    else if (Layer1 = eBottomLayer) or (Layer1 = eBottomOverlay) then
    begin
         if (Layer2 <> eTopLayer) and (Layer2 <> eTopOverlay) then
         begin
              result := True; Exit;
         end;
    end
    else if (Layer1 = eMultiLayer) or (Layer2 = eMultiLayer) then
    begin
         result := True; Exit;
    end;

    result := False;
end;

function Get_Obj_Rect(Obj: IPCB_ObjectClass): TCoordRect;
var
    Rect    : TCoordRect;
    ObjID : Integer;
begin
    ObjID := Obj.ObjectId;
    if ObjID = eBoardObject then
    begin
        Rect := Obj.BoardOutline.BoundingRectangle;
    end
    else if ObjID = eComponentObject then
    begin
        Rect := Obj.BoundingRectangleNoNameCommentForSignals;
    end
    else
    begin
        Rect := Obj.BoundingRectangle;
    end;

    result := Rect;
end;

function Is_Outside_Board(Board: IPCB_Board, Obj: IPCB_ObjectClass): Boolean;
var
    BoardRect, Rect    : TCoordRect;
begin
    Rect := Get_Obj_Rect(Obj);
    BoardRect := Get_Obj_Rect(Board);

    if (Rect.Left < BoardRect.Left) or
       (Rect.Right > BoardRect.Right) or
       (Rect.Bottom < BoardRect.Bottom) or
       (Rect.Top > BoardRect.Top)
    then
    begin
         result := True;
         Exit;
    end;

    result := False;
end;

function TrackInPad(Board: IPCB_Board, Pad: IPCB_Pad, Track: IPCB_Track): Boolean;
var
    Rect    : TCoordRect;
    L, R, T, B  : Integer;
    x, x2, y, y2, dx, dy : Integer;
    InPad1, InPad2 : Boolean;
begin
    if not Is_Same_Side(Pad, Track) then
    begin
         result := False;
         Exit;
    end;

    Rect := Get_Obj_Rect(Pad);

    L := Rect.Left;
    R := Rect.Right;
    T := Rect.Top;
    B := Rect.Bottom;

    x := Track.x1;
    y := Track.y1;

    x2 := Track.x2;
    y2 := Track.y2;

    InPad1 := (x < R) and (x > L) and (y < T) and (y > B);
    InPad2 := (x2 < R) and (x2 > L) and (y2 < T) and (y2 > B);

    if (InPad1 and not(InPad2)) or (InPad2 and not(InPad1)) then
    begin
        result := True;
        Exit;
    end;
    result := False;
end;

function TrackOverPadWidth(Board: IPCB_Board, Pad: IPCB_Pad): Integer;
var
    Iterator      : IPCB_SpatialIterator;
    Track          : IPCB_Track;
    Rect : TCoordRect;
    RectL,RectR,RectB,RectT : TCoord;
    Name : TPCBString;
    Width : Integer;
    Coord : IPCB_Coordinate;
begin
    Rect := Get_Obj_Rect(Pad);
    RectL := Rect.Left;
    RectR := Rect.Right;
    RectT := Rect.Top;
    RectB := Rect.Bottom;

    Iterator := Board.SpatialIterator_Create;
    Iterator.AddFilter_ObjectSet(MkSet(eTrackObject));
    Iterator.AddFilter_LayerSet(MkSet(eTopLayer, eBottomLayer));
    Iterator.AddFilter_Area(RectL, RectB, RectR, RectT);

    Width := 0;
    Track := Iterator.FirstPCBObject;
    While Track <> NIL Do
    Begin
        If (Track.Layer_V6 = Pad.Layer_V6) and TrackInPad(Board, Pad, Track) Then
        Begin
             Width := Width + CoordToMils(Track.Width);
        End;

        Track := Iterator.NextPCBObject;
    End;
    Board.SpatialIterator_Destroy(Iterator);

    result := Width;
end;

function Get_Pad_Count(Cmp: IPCB_Component): Integer;
var
    PadCnt : Integer;
    PadIterator     : IPCB_GroupIterator;
    Pad            : IPCB_Pad;
begin
    PadIterator := Cmp.GroupIterator_Create;
    PadIterator.AddFilter_ObjectSet(MkSet(ePadObject));

    PadCnt := 0;
    Pad := PadIterator.FirstPCBObject;
    While (Pad <> Nil) Do
    Begin
        If Pad.Layer = Cmp.Layer Then
        Begin
            Inc(PadCnt);
        End;
        Pad := PadIterator.NextPCBObject;
    End;
    Cmp.GroupIterator_Destroy(PadIterator);

    result := PadCnt;
end;

function Get_Thermal_Ratio(Board: IPCB_Board, Cmp: IPCB_Component): Double;
var
    PadIterator     : IPCB_GroupIterator;
    Pad            : IPCB_Pad;
    Ratio :   Double;
    W1, W2, Width : Integer;
    PadCnt : Integer;
begin
    PadIterator := Cmp.GroupIterator_Create;
    PadIterator.AddFilter_ObjectSet(MkSet(ePadObject));

    W1 := 0;
    W2 := 0;
    Ratio := 0;
    PadCnt := 1;
    Pad := PadIterator.FirstPCBObject;
    While (Pad <> Nil) Do
    Begin
        If Pad.Layer = Cmp.Layer Then
        Begin
            Width := TrackOverPadWidth(Board, Pad);

            If PadCnt = 1 Then
            Begin
                W1 := Width;
            End
            Else If PadCnt = 2 Then
            Begin
                W2 := Width;
            End;
            Inc(PadCnt);
        End;
        Pad := PadIterator.NextPCBObject;
    End;
    Cmp.GroupIterator_Destroy(PadIterator);

    If (W1 = 0) or (W2 = 0) Then
    Begin
        result := 1000000;
        Exit;
    End;

    Ratio := W1/W2;
    If (W2/W1) > Ratio Then
    Begin
        Ratio := W2/W1;
    End;
    result := Ratio;
end;

{..............................................................................}
procedure SetComponentSelected(Des: String, IsSelected: Boolean, Dummy: Integer);
var
    Iterator : IPCB_BoardIterator;
    Cmp      : IPCB_Component;
begin
    Iterator := GlbBoard.BoardIterator_Create;
    Iterator.AddFilter_ObjectSet(MkSet(eComponentObject));
    Iterator.AddFilter_IPCB_LayerSet(LayerSet.AllLayers);
    Iterator.AddFilter_Method(eProcessAll);

    Cmp := Iterator.FirstPCBObject;
    While Cmp <> Nil Do
    Begin
        If Cmp.Name.Text = Des Then
        Begin
            Cmp.Selected := IsSelected;
            Break;
        End;
        Cmp := Iterator.NextPCBObject;
    End;
    GlbBoard.BoardIterator_Destroy(Iterator);
end;
{..............................................................................}

{..............................................................................}
procedure ZoomToComponent(Des: String, Dummy: Integer);
var
    Iterator : IPCB_BoardIterator;
    Cmp      : IPCB_Component;
    Rect     : TCoordRect;
    Margin   : Integer;
begin
    Iterator := GlbBoard.BoardIterator_Create;
    Iterator.AddFilter_ObjectSet(MkSet(eComponentObject));
    Iterator.AddFilter_IPCB_LayerSet(LayerSet.AllLayers);
    Iterator.AddFilter_Method(eProcessAll);

    Cmp := Iterator.FirstPCBObject;
    While Cmp <> Nil Do
    Begin
        If Cmp.Name.Text = Des Then
        Begin
            Cmp.Selected := True;
            Rect := Cmp.BoundingRectangleNoNameCommentForSignals;
            Margin := MilsToCoord(200);
            GlbBoard.GraphicalView_ZoomOnRect(Rect.Left - Margin, Rect.Bottom - Margin, Rect.Right + Margin, Rect.Top + Margin);
            Break;
        End;
        Cmp := Iterator.NextPCBObject;
    End;
    GlbBoard.BoardIterator_Destroy(Iterator);
end;
{..............................................................................}

{..............................................................................}
procedure SortByRatioDescending(Desigs: TStringList, Ratios: TStringList, Dummy: Integer);
var
    i, j : Integer;
    R1, R2 : Double;
begin
    for i := 0 to Ratios.Count - 2 do
        for j := 0 to Ratios.Count - i - 2 do
        begin
            R1 := StrToFloat(Ratios.Strings[j]);
            R2 := StrToFloat(Ratios.Strings[j + 1]);
            if R1 < R2 then
            begin
                Desigs.Exchange(j, j + 1);
                Ratios.Exchange(j, j + 1);
            end;
        end;
end;
{..............................................................................}

{..............................................................................}
procedure RunAnalysis(TargetLayer: Integer, Dummy: Integer);
Const
    AREA_0603  = 10000;
    MAX_RATIO  = 2.5;
Var
    Iterator       : IPCB_BoardIterator;
    Cmp            : IPCB_Component;
    CmpRect        : TCoordRect;
    CmpArea        : Integer;
    PadCnt         : Integer;
    Ratio          : Double;
    Desigs         : TStringList;
    Ratios         : TStringList;
    i              : Integer;
    Des            : TPCBString;
Begin
    Desigs := TStringList.Create;
    Ratios := TStringList.Create;

    lblInfo.Caption := 'Analyzing...';
    Application.ProcessMessages;
    BeginHourGlass;

    Iterator := GlbBoard.BoardIterator_Create;
    Iterator.AddFilter_ObjectSet(MkSet(eComponentObject));
    Iterator.AddFilter_IPCB_LayerSet(LayerSet.AllLayers);
    Iterator.AddFilter_Method(eProcessAll);

    Cmp := Iterator.FirstPCBObject;
    While (Cmp <> Nil) Do
    Begin
        If (Cmp.Layer = TargetLayer) and Not(Is_Outside_Board(GlbBoard, Cmp)) Then
        Begin
            CmpRect := Get_Obj_Rect(Cmp);
            CmpArea := CoordToMils(CmpRect.Right - CmpRect.Left) * CoordToMils(CmpRect.Top - CmpRect.Bottom);

            If CmpArea < AREA_0603 Then
            Begin
                PadCnt := Get_Pad_Count(Cmp);
                If PadCnt = 2 Then
                Begin
                    Ratio := Get_Thermal_Ratio(GlbBoard, Cmp);
                    If (Ratio >= MAX_RATIO) and (Ratio < 100) Then
                    Begin
                        Des := Cmp.Name.Text;
                        Desigs.Add(Des);
                        Ratios.Add(FormatFloat('0.00', Ratio));
                    End;
                End;
            End;
        End;
        Cmp := Iterator.NextPCBObject;
    End;
    GlbBoard.BoardIterator_Destroy(Iterator);

    EndHourGlass;

    If Desigs.Count = 0 Then
    Begin
        StringGrid.RowCount := 2;
        StringGrid.Cells[0, 1] := '';
        StringGrid.Cells[1, 1] := '';
        lblInfo.Caption := 'No tombstone risks found (ratio > ' + FormatFloat('0.0', MAX_RATIO) + ')';
        Desigs.Free;
        Ratios.Free;
        Exit;
    End;

    SortByRatioDescending(Desigs, Ratios, 0);

    StringGrid.RowCount := Desigs.Count + 1;
    For i := 0 to Desigs.Count - 1 Do
    Begin
        StringGrid.Cells[0, i + 1] := Desigs.Strings[i];
        StringGrid.Cells[1, i + 1] := Ratios.Strings[i];
    End;

    lblInfo.Caption := IntToStr(Desigs.Count) + ' tombstone risks found (ratio > ' + FormatFloat('0.0', MAX_RATIO) + ')';

    Desigs.Free;
    Ratios.Free;
End;
{..............................................................................}

{..............................................................................}
procedure TFormTombstone.StringGridDblClick(Sender: TObject);
var
    Row : Integer;
begin
    Row := StringGrid.Row;
    if (Row < 1) or (Row >= StringGrid.RowCount) then Exit;
    if StringGrid.Cells[0, Row] = '' then Exit;
    GlbZoomRow := Row;
    Self.Position := poDesigned;
    Self.ModalResult := 100;
end;
{..............................................................................}

{..............................................................................}
procedure TFormTombstone.btnCloseClick(Sender: TObject);
begin
    Self.ModalResult := mrCancel;
end;
{..............................................................................}

{..............................................................................}
procedure TFormTombstone.btnHideClick(Sender: TObject);
begin
    GlbHideSeconds := StrToIntDef(txtHideSeconds.Text, 10);
    If GlbHideSeconds < 1 Then GlbHideSeconds := 1;
    Self.Position := poDesigned;
    Self.ModalResult := 101;
end;
{..............................................................................}

{..............................................................................}
procedure TFormTombstone.btnRunClick(Sender: TObject);
var
    TargetLayer : Integer;
begin
    If GlbPrevDes <> '' Then
    Begin
        SetComponentSelected(GlbPrevDes, False, 0);
        GlbPrevDes := '';
    End;

    If cbLayer.ItemIndex = 1 Then TargetLayer := eBottomLayer
    Else TargetLayer := eTopLayer;

    RunAnalysis(TargetLayer, 0);
end;
{..............................................................................}

{..............................................................................}
Procedure RunFindTombstones;
Var
    mr  : Integer;
    Des : TPCBString;
    i   : Integer;
Begin
    GlbBoard := PCBServer.GetCurrentPCBBoard;
    If GlbBoard = Nil Then Exit;

    GlbPrevDes := '';

    cbLayer.Items.Clear;
    cbLayer.Items.Add('Top Layer');
    cbLayer.Items.Add('Bottom Layer');
    cbLayer.ItemIndex := 0;

    StringGrid.ColCount := 2;
    StringGrid.RowCount := 2;
    StringGrid.FixedRows := 1;
    StringGrid.FixedCols := 0;
    StringGrid.Cells[0, 0] := 'Designator';
    StringGrid.Cells[1, 0] := 'Copper Ratio';
    StringGrid.Cells[0, 1] := '';
    StringGrid.Cells[1, 1] := '';
    StringGrid.ColWidths[0] := 200;
    StringGrid.ColWidths[1] := 180;

    lblInfo.Caption := 'Select a layer and click Analyze.';

    Repeat
        mr := FormTombstone.ShowModal;
        If mr = 100 Then
        Begin
            If GlbPrevDes <> '' Then SetComponentSelected(GlbPrevDes, False, 0);
            Des := StringGrid.Cells[0, GlbZoomRow];
            ZoomToComponent(Des, 0);
            GlbPrevDes := Des;
        End
        Else If mr = 101 Then
        Begin
            For i := 0 To GlbHideSeconds * 10 - 1 Do
            Begin
                Sleep(100);
                Application.ProcessMessages;
            End;
        End;
    Until (mr <> 100) and (mr <> 101);

    If GlbPrevDes <> '' Then SetComponentSelected(GlbPrevDes, False, 0);
End;
{..............................................................................}
