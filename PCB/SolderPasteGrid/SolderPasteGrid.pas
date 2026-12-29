{..............................................................................}
{ Summary Solder Paste Mask Grid script.                                       }
{                 aka: Paste Mask Lattice, Paste Mask Hatch                    }
{         Creates a Footprint's Paste Mask as a Grid instead of                }
{         just matching the pad size w/ expansion setting                      }
{                                                                              }
{ Manual mode:    finds a grid of square blocks from a minimum block size,     }
{                 a minimum gap and a minimum coverage.                        }
{ Automatic mode: finds the block size and count from only the coverage and    }
{                 the minimum gap. It splits the paste into as many blocks     }
{                 as fit, so flux has the most paths to outgas.                }
{                                                                              }
{ To use the script:                                                           }
{  1/ Select the footprint's center pad.                                       }
{  2/ Execute the script                                                       }
{..............................................................................}
Interface

Type
  TTextForm = class(TForm)
    lblPad          : TLabel;
    gbMode          : TGroupBox;
    rbManual        : TRadioButton;
    rbAuto          : TRadioButton;
    gbSettings      : TGroupBox;
    lblMinCover     : TLabel;
    txtMinCover     : TEdit;
    lblMinGap       : TLabel;
    txtMinGap       : TEdit;
    lblMinGridSize  : TLabel;
    txtMinGridSize  : TEdit;
    cbEdgeGap       : TCheckBox;
    gbResult        : TGroupBox;
    lblBlocks       : TLabel;
    lblBlocksValue  : TLabel;
    lblSize         : TLabel;
    lblSizeValue    : TLabel;
    lblGap          : TLabel;
    lblGapValue     : TLabel;
    lblCover        : TLabel;
    lblCoverValue   : TLabel;
    gbPreview       : TGroupBox;
    imgPreview      : TImage;
    lblStatus       : TLabel;
    bRun            : TButton;
    bCancel         : TButton;
    procedure SettingChanged(Sender: TObject);
    procedure bRunClick(Sender: TObject);
    procedure bCancelClick(Sender: TObject);
  End;

Var
  TextForm  : TTextForm;
  Board     : IPCB_Board;
  CenterPad : IPCB_Pad;
  Ready     : Boolean;   // The pad has been found, so the dialog can work out a grid

  // Pad size in mils, as seen on the board (a pad rotated by 90 is swapped)
  PadW, PadH : Double;

  // The grid found by FindManualGrid or FindAutoGrid. Sizes are in mils.
  GridNx, GridNy : Integer;
  BlockW, BlockH : Double;
  GapX, GapY     : Double;

Implementation

Const
  INTERN2MIL     = 10000;     // Internal Unit Conversion to mils
  GRID_SIZE_INC  = 5;         // Manual mode: Grid Size Increments in mils
  MIN_AUTO_BLOCK = 16;        // Automatic mode: smallest block side in mils. Keeps the stencil area
                              // ratio, side / (4 * thickness), above 0.66 up to a 6 mil stencil,
                              // so the paste releases.
  MAX_BLOCKS     = 5000;      // More than this is a typo, and would take too long to draw
  ROUND_OFF      = 0.000001;  // Floating point slack when comparing sizes
  COLOR_PAD      = $004040D0; // Preview colors, as $00BBGGRR
  COLOR_PASTE    = $00C8C8C8;

{***********************************************************************************
 * Function: RemoveExistingPaste
 *
 * Description: Using the given pad object, set the paste mask expansion negative
 *              enough that there is no paste mask associated with the pad except
 *              for what may be added later as Fills on the Top Paste layer.
 *
 * Input Parameters:    Pad - Center Pad object of Footprint
 *
 * Returns: None
 *
 ************************************************************************************}
function RemoveExistingPaste(Pad: IPCB_Primitive);
var
    Padcache      : TPadCache;
    Pad_h, Pad_w  : Double;
    Paste_Exp     : Double;
begin
    Pad_h := Pad.TopXSize;
    Pad_w := Pad.TopYSize;
    Paste_Exp := Pad.PasteMaskExpansion;

    Padcache := Pad.GetState_Cache;
    Padcache.PasteMaskExpansionValid := eCacheManual;

    If (Paste_Exp > -Pad_w) or (Paste_Exp > -Pad_h) Then
    Begin
         If (Pad_w > Pad_h) Then
         Begin
              Padcache.PasteMaskExpansion := -Pad_w;
         End
         Else
         Begin
              Padcache.PasteMaskExpansion := -Pad_h;
         End;
    End;

	PCBServer.SendMessageToRobots(Pad.I_ObjectAddress, c_Broadcast, PCBM_BeginModify, c_NoEventData);
    Pad.SetState_Cache := Padcache;
	PCBServer.SendMessageToRobots(Pad.I_ObjectAddress, c_Broadcast, PCBM_EndModify, c_NoEventData); 
end;

{***********************************************************************************
 * Function: FindCenterPad
 *
 * Description: Finds the selected Top Layer pad on the footprint's origin.
 *
 * Returns: The pad, or Nil if there isn't one
 *
 ************************************************************************************}
function FindCenterPad(Dummy: Integer): IPCB_Pad;
var
    Iterator : IPCB_BoardIterator;
    Pad      : IPCB_Pad;
begin
    Result := Nil;

    Iterator := Board.BoardIterator_Create;
    Iterator.AddFilter_ObjectSet(MkSet(ePadObject));
    Iterator.AddFilter_LayerSet(MkSet(eTopLayer));
    Iterator.AddFilter_Method(eProcessAll);

    Pad := Iterator.FirstPCBObject;
    While (Pad <> Nil) and (Result = Nil) Do
    Begin
        If Pad.Selected and (Pad.x = Board.XOrigin) and (Pad.y = Board.YOrigin) Then
            Result := Pad;
        Pad := Iterator.NextPCBObject;
    End;
    Board.BoardIterator_Destroy(Iterator);
end;

{***********************************************************************************
 * Function: GapBetween
 *
 * Description: Works out the gap that spreads Count blocks over the pad.
 *
 * Input Parameters:    Pad_Len - Pad width or height in mils
 *                      Block_Len - Block width or height in mils
 *                      Count - Number of blocks along that side
 *                      Edge_Gap - True to leave the same gap at the pad edges,
 *                                 False to put the outer blocks on the pad edges
 *
 * Returns: Gap in mils, 0 if there is no gap (one block and no edge gap)
 *
 ************************************************************************************}
function GapBetween(Pad_Len: Double; Block_Len: Double; Count: Integer; Edge_Gap: Boolean): Double;
begin
    If Edge_Gap Then
        Result := (Pad_Len - Count*Block_Len)/(Count + 1)
    Else If Count > 1 Then
        Result := (Pad_Len - Count*Block_Len)/(Count - 1)
    Else
        Result := 0;
end;

{***********************************************************************************
 * Function: FindManualGrid
 *
 * Description: Finds the smallest square block, starting from the minimum and
 *              growing in steps of GRID_SIZE_INC, that covers the minimum area
 *              when as many blocks as the minimum gap allows are put on the pad.
 *              The result goes in GridNx, GridNy, BlockW, BlockH, GapX and GapY.
 *
 * Input Parameters:    Min_Grid_Size - Minimum block size in mils, where
 *                                      size = width = height.
 *                      Min_Gap - Minimum distance between blocks in mils.
 *                      Min_Cover - Minimum percentage of paste mask coverage w/
 *                                  respect to the pad area.
 *                      Edge_Gap - True to also leave the gap at the pad edges.
 *
 * Returns: True if there is such a grid
 *
 ************************************************************************************}
function FindManualGrid(Min_Grid_Size: Double; Min_Gap: Double; Min_Cover: Double; Edge_Gap: Boolean): Boolean;
var
    Grid_Size : Double;
    Edge      : Double;
    Fits      : Boolean;
begin
    Result := False;

    // n blocks need n+1 gaps with a gap at the pad edges, n-1 without
    If Edge_Gap Then
        Edge := Min_Gap
    Else
        Edge := -Min_Gap;

    Grid_Size := Min_Grid_Size;
    Fits := True;
    While Fits and (Not Result) Do
    Begin
        GridNx := Floor((PadW - Edge)/(Grid_Size + Min_Gap) + ROUND_OFF);
        GridNy := Floor((PadH - Edge)/(Grid_Size + Min_Gap) + ROUND_OFF);
        Fits := (GridNx > 0) and (GridNy > 0);

        If Fits Then
        Begin
            If Grid_Size*Grid_Size*GridNx*GridNy*100 >= Min_Cover*PadW*PadH - ROUND_OFF Then
                Result := True
            Else
                Grid_Size := Grid_Size + GRID_SIZE_INC;
        End;
    End;

    If Result Then
    Begin
        BlockW := Grid_Size;
        BlockH := Grid_Size;
        GapX := GapBetween(PadW, BlockW, GridNx, Edge_Gap);
        GapY := GapBetween(PadH, BlockH, GridNy, Edge_Gap);
    End;
end;

{***********************************************************************************
 * Function: FindAutoGrid
 *
 * Description: Finds the grid with the most blocks that covers exactly the asked
 *              for area, with the same gap everywhere and that gap no smaller than
 *              the minimum. Grids with equally many blocks go to the one whose
 *              blocks are closest to square.
 *              The result goes in GridNx, GridNy, BlockW, BlockH, GapX and GapY.
 *
 *              For nx by ny blocks with kx and ky gaps, the gap g comes from
 *                 (PadW - kx*g)*(PadH - ky*g) = coverage*PadW*PadH
 *              which is a quadratic in g. The smaller root is the one that fits.
 *
 * Input Parameters:    Min_Gap - Minimum distance between blocks in mils.
 *                      Cover - Percentage of paste mask coverage w/ respect to
 *                              the pad area.
 *                      Edge_Gap - True to also leave the gap at the pad edges.
 *
 * Returns: True if there is such a grid
 *
 ************************************************************************************}
function FindAutoGrid(Min_Gap: Double; Cover: Double; Edge_Gap: Boolean): Boolean;
var
    nx, ny, kx, ky      : Integer;
    qa, qb, qc, qd      : Double;
    g, bw, bh           : Double;
    Aspect, Best_Aspect : Double;
    Best_Count          : Integer;
    More                : Boolean;
begin
    Best_Count := 0;
    Best_Aspect := 0;
    qc := (1 - Cover/100)*PadW*PadH;

    For nx := 1 To Floor(PadW/MIN_AUTO_BLOCK) Do
    Begin
        ny := 1;
        // One block without an edge gap has no gaps to size, so it isn't a grid
        If (nx = 1) and (Not Edge_Gap) Then ny := 2;

        More := True;
        While More Do
        Begin
            If Edge_Gap Then
            Begin
                kx := nx + 1;
                ky := ny + 1;
            End
            Else
            Begin
                kx := nx - 1;
                ky := ny - 1;
            End;

            qa := kx*ky;
            qb := kx*PadH + ky*PadW;
            qd := qb*qb - 4*qa*qc;
            If qd < 0 Then qd := 0;  // Only ever negative by rounding
            g := 2*qc/(qb + Sqrt(qd));
            bw := (PadW - kx*g)/nx;
            bh := (PadH - ky*g)/ny;

            // Another row only makes the gap and the block height smaller
            More := (g >= Min_Gap - ROUND_OFF) and (bh >= MIN_AUTO_BLOCK - ROUND_OFF);

            If More and (bw >= MIN_AUTO_BLOCK - ROUND_OFF) Then
            Begin
                If bw > bh Then
                    Aspect := bw/bh
                Else
                    Aspect := bh/bw;

                If (nx*ny > Best_Count) or ((nx*ny = Best_Count) and (Aspect < Best_Aspect - ROUND_OFF)) Then
                Begin
                    Best_Count := nx*ny;
                    Best_Aspect := Aspect;
                    GridNx := nx;
                    GridNy := ny;
                    BlockW := bw;
                    BlockH := bh;
                End;
            End;

            ny := ny + 1;
        End;
    End;

    Result := (Best_Count > 0);
    If Result Then
    Begin
        GapX := GapBetween(PadW, BlockW, GridNx, Edge_Gap);
        GapY := GapBetween(PadH, BlockH, GridNy, Edge_Gap);
    End;
end;

{***********************************************************************************
 * Function: AutoFailText
 *
 * Description: Explains why FindAutoGrid found nothing.
 *
 * Input Parameters:    Same as FindAutoGrid
 *
 * Returns: Message for the dialog
 *
 ************************************************************************************}
function AutoFailText(Min_Gap: Double; Cover: Double; Edge_Gap: Boolean): String;
var
    Max_Cover : Double;
    Long_Side : Double;
begin
    // The fewest gaps give the most coverage: only the edge gap, or one gap
    // across the longer side
    If Edge_Gap Then
    Begin
        Max_Cover := 0;
        If (PadW > 2*Min_Gap) and (PadH > 2*Min_Gap) Then
            Max_Cover := 100*(PadW - 2*Min_Gap)*(PadH - 2*Min_Gap)/(PadW*PadH);
    End
    Else
    Begin
        Long_Side := PadW;
        If PadH > PadW Then Long_Side := PadH;
        Max_Cover := 100*(1 - Min_Gap/Long_Side);
        If Max_Cover < 0 Then Max_Cover := 0;
    End;

    If Cover > Max_Cover Then
        Result := 'No grid fits. With this gap, the pad can have at most ' + FormatFloat('0.#', Floor(Max_Cover*10)/10) + ' % coverage.'
    Else
        Result := 'No grid fits. The blocks would be smaller than ' + IntToStr(MIN_AUTO_BLOCK) + ' mil.';
end;

{***********************************************************************************
 * Function: GapText
 *
 * Description: Describes the gaps of the grid, for the dialog.
 *
 * Input Parameters:    Edge_Gap - True if there is a gap at the pad edges
 *
 * Returns: Text such as '7.0 mil' or 'x 10.7, y 9.3 mil'
 *
 ************************************************************************************}
function GapText(Edge_Gap: Boolean): String;
var
    Has_X, Has_Y : Boolean;
begin
    Has_X := Edge_Gap or (GridNx > 1);
    Has_Y := Edge_Gap or (GridNy > 1);

    If Has_X and Has_Y and (Abs(GapX - GapY) >= 0.05) Then
        Result := 'x ' + FormatFloat('0.0', GapX) + ', y ' + FormatFloat('0.0', GapY) + ' mil'
    Else If Has_X Then
        Result := FormatFloat('0.0', GapX) + ' mil'
    Else If Has_Y Then
        Result := FormatFloat('0.0', GapY) + ' mil'
    Else
        Result := '-';
end;

{***********************************************************************************
 * Function: DrawPreview
 *
 * Description: Draws the pad to scale in the dialog, with the grid on it.
 *
 * Input Parameters:    Show_Grid - False to draw only the pad
 *
 * Returns: None
 *
 ************************************************************************************}
procedure DrawPreview(Show_Grid: Boolean);
const
    MARGIN = 8;
var
    Img_W, Img_H     : Integer;
    Scale            : Double;
    Center_X, Center_Y : Double;
    Left_X, Top_Y    : Double;
    i, j             : Integer;
begin
    Img_W := TextForm.imgPreview.Width;
    Img_H := TextForm.imgPreview.Height;
    Center_X := Img_W/2;
    Center_Y := Img_H/2;

    Scale := (Img_W - 2*MARGIN)/PadW;
    If (Img_H - 2*MARGIN)/PadH < Scale Then
        Scale := (Img_H - 2*MARGIN)/PadH;

    TextForm.imgPreview.Canvas.Brush.Color := clWhite;
    TextForm.imgPreview.Canvas.Pen.Color := clSilver;
    TextForm.imgPreview.Canvas.Rectangle(0, 0, Img_W, Img_H);

    TextForm.imgPreview.Canvas.Brush.Color := COLOR_PAD;
    TextForm.imgPreview.Canvas.Pen.Color := COLOR_PAD;
    TextForm.imgPreview.Canvas.Rectangle(Round(Center_X - PadW*Scale/2), Round(Center_Y - PadH*Scale/2),
                                         Round(Center_X + PadW*Scale/2), Round(Center_Y + PadH*Scale/2));
    If Not Show_Grid Then Exit;

    TextForm.imgPreview.Canvas.Brush.Color := COLOR_PASTE;
    TextForm.imgPreview.Canvas.Pen.Color := COLOR_PASTE;
    For i := 0 To GridNx - 1 Do
    Begin
        Left_X := Center_X + Scale*(i*(BlockW + GapX) - (GridNx*BlockW + (GridNx - 1)*GapX)/2);
        For j := 0 To GridNy - 1 Do
        Begin
            Top_Y := Center_Y + Scale*(j*(BlockH + GapY) - (GridNy*BlockH + (GridNy - 1)*GapY)/2);
            TextForm.imgPreview.Canvas.Rectangle(Round(Left_X), Round(Top_Y),
                                                 Round(Left_X + BlockW*Scale), Round(Top_Y + BlockH*Scale));
        End;
    End;
end;

{***********************************************************************************
 * Function: UpdateGrid
 *
 * Description: Works out the grid from the settings in the dialog, and shows it
 *              or the reason there isn't one.
 *
 * Input Parameters:    None
 *
 * Returns: None
 *
 ************************************************************************************}
procedure UpdateGrid(Dummy: Integer);
var
    Min_Cover, Min_Gap, Min_Grid_Size : Double;
    Edge_Gap                          : Boolean;
    Status                            : String;
begin
    // Automatic mode covers exactly the area asked for, and finds the block size itself
    TextForm.txtMinGridSize.Enabled := TextForm.rbManual.Checked;
    TextForm.lblMinGridSize.Enabled := TextForm.rbManual.Checked;
    If TextForm.rbManual.Checked Then
        TextForm.lblMinCover.Caption := 'Minimum coverage (%)'
    Else
        TextForm.lblMinCover.Caption := 'Coverage (%)';

    Min_Cover := StrToFloatDef(TextForm.txtMinCover.Text, -1);
    Min_Gap := StrToFloatDef(TextForm.txtMinGap.Text, -1);
    Min_Grid_Size := StrToFloatDef(TextForm.txtMinGridSize.Text, -1);
    Edge_Gap := TextForm.cbEdgeGap.Checked;

    Status := '';
    If (Min_Cover <= 0) or (Min_Cover >= 100) Then
        Status := 'Enter a coverage between 0 and 100 %.'
    Else If Min_Gap <= 0 Then
        Status := 'Enter a gap larger than 0 mil.'
    Else If TextForm.rbAuto.Checked Then
    Begin
        If Not FindAutoGrid(Min_Gap, Min_Cover, Edge_Gap) Then
            Status := AutoFailText(Min_Gap, Min_Cover, Edge_Gap);
    End
    Else If Min_Grid_Size <= 0 Then
        Status := 'Enter a block size larger than 0 mil.'
    Else If Not FindManualGrid(Min_Grid_Size, Min_Gap, Min_Cover, Edge_Gap) Then
        Status := 'No grid fits. Lower the coverage, the gap or the block size.';

    If Status = '' Then
    Begin
        If GridNx*GridNy > MAX_BLOCKS Then
            Status := 'That is more than ' + IntToStr(MAX_BLOCKS) + ' blocks. Raise the gap or the block size.';
    End;

    If Status = '' Then
    Begin
        TextForm.lblBlocksValue.Caption := IntToStr(GridNx) + ' x ' + IntToStr(GridNy) + ' (' + IntToStr(GridNx*GridNy) + ')';
        TextForm.lblSizeValue.Caption := FormatFloat('0.0', BlockW) + ' x ' + FormatFloat('0.0', BlockH) + ' mil';
        TextForm.lblGapValue.Caption := GapText(Edge_Gap);
        TextForm.lblCoverValue.Caption := FormatFloat('0.0', 100*BlockW*BlockH*GridNx*GridNy/(PadW*PadH)) + ' %';
    End
    Else
    Begin
        TextForm.lblBlocksValue.Caption := '-';
        TextForm.lblSizeValue.Caption := '-';
        TextForm.lblGapValue.Caption := '-';
        TextForm.lblCoverValue.Caption := '-';
    End;

    TextForm.lblStatus.Caption := Status;
    TextForm.bRun.Enabled := (Status = '');
    DrawPreview(Status = '');
end;

{***********************************************************************************
 * Function: CreatePasteGrid
 *
 * Description: Removes the pad's own paste mask, and adds the grid found by
 *              UpdateGrid to the Top Paste layer as fills, centered on the pad.
 *
 * Input Parameters:    None
 *
 * Returns: None
 *
 ************************************************************************************}
procedure CreatePasteGrid(Dummy: Integer);
var
    i, j             : Integer;
    Fill             : IPCB_Fill;
    fill_x1, fill_y1 : Double;
begin
    PCBServer.PreProcess;
    Try
        // Set Paste Mask Expansion To Remove Current Paste Mask
        RemoveExistingPaste(CenterPad);

        For i := 0 To GridNx - 1 Do
        Begin
            For j := 0 To GridNy - 1 Do
            Begin
                fill_x1 := i*(BlockW + GapX) - (GridNx*BlockW + (GridNx - 1)*GapX)/2;
                fill_y1 := j*(BlockH + GapY) - (GridNy*BlockH + (GridNy - 1)*GapY)/2;

                // Create Fill
                Fill := PCBServer.PCBObjectFactory(eFillObject, eNoDimension, eCreate_Default);
                Fill.X1Location := CenterPad.x + Round(fill_x1*INTERN2MIL);
                Fill.Y1Location := CenterPad.y + Round(fill_y1*INTERN2MIL);
                Fill.X2Location := CenterPad.x + Round((fill_x1 + BlockW)*INTERN2MIL);
                Fill.Y2Location := CenterPad.y + Round((fill_y1 + BlockH)*INTERN2MIL);
                Fill.Layer := eTopPaste;
                Fill.Rotation := 0;

                PCBServer.SendMessageToRobots(Fill.I_ObjectAddress, c_Broadcast, PCBM_BeginModify, c_NoEventData);
                // Add a new Fill into the PCB design database.
                Board.AddPCBObject(Fill);
                PCBServer.SendMessageToRobots(Fill.I_ObjectAddress, c_Broadcast, PCBM_EndModify, c_NoEventData);
            End;
        End;
    Finally
        PCBServer.PostProcess;
    End;

    // Refresh the PCB document
    ResetParameters;
    AddStringParameter('Action', 'All');
    RunProcess('PCB:Zoom');
end;

{***********************************************************************************
 * Function: SettingChanged
 *
 * Description: Handler for every setting in the dialog. Updates the grid.
 *
 * Input Parameters:    Sender object.
 *
 * Returns: None
 *
 ************************************************************************************}
procedure TTextForm.SettingChanged(Sender: TObject);
begin
    // Loading the form also fires this, before there is a pad
    If Ready Then UpdateGrid(0);
end;

{***********************************************************************************
 * Function: bRunClick
 *
 * Description: Create Grid Button Handler. Adds the grid shown in the dialog.
 *
 * Input Parameters:    Sender object.
 *
 * Returns: None
 *
 ************************************************************************************}
procedure TTextForm.bRunClick(Sender: TObject);
begin
    Close;
    CreatePasteGrid(0);
end;

procedure TTextForm.bCancelClick(Sender: TObject);
begin
    Close;
end;

{***********************************************************************************
 * Function: RunSolderPasteGrid
 *
 * Description: Main. Finds the selected center pad and calls GUI.
 *
 * Input Parameters:    None.
 *
 * Returns: None
 *
 ************************************************************************************}
Procedure RunSolderPasteGrid;
Begin
    Ready := False;

    // Retrieve the current board
    Board := PCBServer.GetCurrentPCBBoard;
    If Board = Nil Then
    Begin
        ShowMessage('Open the footprint in a PCB library first.');
        Exit;
    End;

    CenterPad := FindCenterPad(0);
    If CenterPad = Nil Then
    Begin
        ShowMessage('Select the footprint''s center pad first. It must be on the Top Layer and at the footprint''s origin.');
        Exit;
    End;

    PadW := CoordToMils(CenterPad.TopXSize);
    PadH := CoordToMils(CenterPad.TopYSize);
    If (CenterPad.Rotation = 90) or (CenterPad.Rotation = 270) Then
    Begin
        PadW := CoordToMils(CenterPad.TopYSize);
        PadH := CoordToMils(CenterPad.TopXSize);
    End;

    TextForm.lblPad.Caption := 'Pad ' + CenterPad.Name + ': ' + FormatFloat('0.#', PadW) + ' x ' + FormatFloat('0.#', PadH) + ' mil';
    Ready := True;
    UpdateGrid(0);
    TextForm.ShowModal;
    Ready := False;
End;

