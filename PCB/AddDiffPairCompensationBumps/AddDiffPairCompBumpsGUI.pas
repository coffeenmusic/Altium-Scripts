var
    Board    : IPCB_Board;
    ResultList : TStringList;
    SmartPlace, RunningGUI: Boolean;

function GetTrackRotation(trk: IPCB_Track, Center: Boolean) : Double;
var
    Rot: Double;
    dx, dy: Double;
begin
    dx := trk.x2 - trk.x1;
    dy := trk.y2 - trk.y1;

    Rot := RadToDeg(arctan(dy/dx));

    if (dx >= 0) and (dy >= 0) then
    begin
        Rot := Rot + 0;
    end
    else if (dx < 0) and (dy >= 0) then
    begin
        Rot := Rot + 180;
    end
    else if (dx < 0) and (dy < 0) then
    begin
        Rot := Rot + 180;
    end
    else
    begin
        Rot := Rot + 360;
    end;

    // Return angle between 180 & negative 180 instead of 0 & 360
    if (Center) and (Rot > 180) then
    begin
        Rot := Rot - 360;
    end;

    result := Rot;
end;

function GetSelectedTrackList(NetName: String) : TInterfaceList;
var
    TrackList : TInterfaceList;
    i : Integer;
begin
   if Board.SelectecObjectCount = 0 then
   begin
      result := NIL;
      exit;
   end;

   TrackList := TInterfaceList.Create;
   for i := 0 to Board.SelectecObjectCount - 1 do
   begin
      if Board.SelectecObject[i].ObjectId = eTrackObject then
      begin
          // Ignore micro-segments (the 1 to 6 unit jogs Altium leaves behind
          // when routing is nudged). They carry no length worth compensating,
          // their direction is meaningless, and they corrupted the bend count.
          // Their neighbours still touch through their own widths, so the run
          // stays connected without them.
          if Board.SelectecObject[i].GetState_Length < 2000 then continue;   // 2000 units = 0.2 mil

          if (NetName = '') or (Board.SelectecObject[i].Net.Name = NetName) then
          begin
              TrackList.Add(Board.SelectecObject[i]);
          end;
      end;
   end;
   result := TrackList;
end;

function GetSelectedNetList(Board: IPCB_Board) : TStringList;
var
    Nets : TStringList;
    trk: IPCB_Track;
    i : Integer;
begin
   if Board.SelectecObjectCount = 0 then exit;

   Nets := TStringList.Create;
   Nets.Sorted := True;
   Nets.Duplicates := dupIgnore;

   for i := 0 to Board.SelectecObjectCount - 1 do
   begin
      if Board.SelectecObject[i].ObjectId = eTrackObject then
      begin
         trk := Board.SelectecObject[i];
         if trk.Net.InDifferentialPair then Nets.Add(trk.Net.Name);
      end;
   end;
   result := Nets;
end;

function CalculateBump(trace_width: Double, diff_gap: Double, var side_len: Double, var top_len: Double) : Boolean;
var
    diff_pitch, bump_inner, bend45extra: Double;
begin
   diff_pitch := trace_width + diff_gap;
   bend45extra := 2*diff_pitch/Tan(DegToRad(135/2));
   bump_inner := (bend45extra/2)/(2*(Sqrt(2)-1));

   side_len := bump_inner/Sin(DegToRad(45));
   top_len := 3*trace_width;
end;

function CopyTrack(ReferenceTrack: IPCB_Track) : IPCB_Track;
var
    Seg: IPCB_Track;
begin
   Seg := PCBServer.PCBObjectFactory(eTrackObject, eNoDimension, eCreate_Default);
   Seg := ReferenceTrack.Replicate;
   result := Seg;
end;

function CopyList(TrackList: TInterfaceList, Reverse: Boolean) : TInterfaceList;
var
    i: Integer;
    copyList: TInterfaceList;
begin
    copyList := TInterfaceList.Create;
    for i:=0 to TrackList.Count - 1 do
    begin
        if Reverse then
        begin
            copyList.Add(TrackList[TrackList.Count - 1 - i]);
        end
        else
        begin
            copyList.Add(TrackList[i]);
        end;
    end;
    result := copyList;
end;

function GetMinTrackDistance(Track1: IPCB_Track, Track2: IPCB_Track): Double;
var
    minDist, tmpDist: Double;
begin
    minDist := abs(Track1.x1 - Track2.x1) + abs(Track1.y1 - Track2.y1);

    tmpDist := abs(Track1.x1 - Track2.x2) + abs(Track1.y1 - Track2.y2);
    if tmpDist < minDist then
    begin
        minDist := tmpDist;
    end;

    tmpDist := abs(Track1.x2 - Track2.x1) + abs(Track1.y2 - Track2.y1);
    if tmpDist < minDist then
    begin
        minDist := tmpDist;
    end;

    tmpDist := abs(Track1.x2 - Track2.x2) + abs(Track1.y2 - Track2.y2);
    if tmpDist < minDist then
    begin
        minDist := tmpDist;
    end;
    result := minDist;
end;

function GetNextConnectedTrack(OriginalTrackList: TInterfaceList, Net: String, PrevTrk: IPCB_Track, CurTrk: IPCB_Track) : IPCB_Track;
var
    TrackList, Touching: TInterfaceList;
    i, dist, minLen: Integer;
    trk, minTrk : IPCB_Track;
    uniqueId, PrevuniqueId, CuruniqueId: String;
    Rect : TCoordRect;
    minDist: Double;
begin
   TrackList := CopyList(OriginalTrackList, False);
   Touching := TInterfaceList.Create;

   if TrackList.IndexOf(CurTrk) >= 0 then
   begin
      TrackList.Remove(CurTrk);
   end
   else if TrackList.IndexOf(PrevTrk) >= 0 then
   begin
       TrackList.Remove(PrevTrk);
   end;

   for i := 0 to TrackList.Count - 1 do
   begin
      trk := TrackList[i];

      if Net = trk.Net.Name then
      begin
          dist := CoordToMils(Board.PrimPrimDistance(CurTrk, trk));
          if Board.PrimPrimDistance(CurTrk, trk) = 0 then
          begin
              Touching.Add(trk);
          end;
      end;
   end;

   if Touching.Count = 0 then
   begin
      result := nil;
   end
   else if Touching.Count = 1 then
   begin
      result := Touching[0];
   end
   else
   begin
      for i:=0 to Touching.Count - 1 do
      begin
          trk := Touching[i];
          if (i = 0) or (GetMinTrackDistance(CurTrk, trk) < minDist) then
          begin
              minDist := GetMinTrackDistance(CurTrk, trk);
              minTrk := trk;
          end;
      end;
      result := minTrk;
   end;
end;


function GetMatchingPairTrack(Track: IPCB_Track, TrackList: TInterfaceList) : IPCB_Track;
var
    MatchingTrack, Track2: IPCB_Track;
    i, minDistance: Integer;
begin
    for i:= 0 to TrackList.Count - 1 do
    begin
        Track2 := TrackList[i];
        if (i = 0) or (Board.PrimPrimDistance(Track, Track2) < minDistance) then
        begin
            minDistance := Board.PrimPrimDistance(Track, Track2);
            MatchingTrack := Track2;
        end;
    end;
    result := MatchingTrack;
end;

function GetEndTrack(OriginalTrackList: TInterfaceList, NetName: String) : IPCB_Track;
var
    TrackList: TInterfaceList;
    Track, PrevTrack: IPCB_Track;
    i: Integer;
    Rect: TCoordRect;
begin
   TrackList := CopyList(OriginalTrackList, False);

   for i:= 0 to TrackList.Count - 1 do
   begin
       Track := TrackList[i];
       if Track.Net.Name = NetName then break;
   end;

   while True do
   begin
       PrevTrack := Track;
       Track := GetNextConnectedTrack(TrackList, NetName, PrevTrack, Track);
       if (Track <> nil) and (TrackList.Count > 0) then
       begin
          TrackList.Remove(Track);
       end
       else
       begin
           result := PrevTrack;
           exit;
       end;
   end;
end;

function SortTrackList(TrackList: TInterfaceList) : TInterfaceList;
var
    Track, PrevTrack: IPCB_Track;
    i: Integer;
    SortedTrackList: TInterfaceList;
    NetName: String;
begin
    NetName := TrackList[0].Net.Name;
    Track := GetEndTrack(TrackList, TrackList[0].Net.Name);
    TrackList.Remove(Track);

    SortedTrackList := TInterfaceList.Create;
    SortedTrackList.Add(Track);

    while TrackList.Count > 0 do
    begin
       PrevTrack := Track;
       Track := GetNextConnectedTrack(TrackList, NetName, PrevTrack, Track);

       if (Track <> nil) and (TrackList.Count > 0) then
       begin
          SortedTrackList.Add(Track);
          TrackList.Remove(Track);
       end
       else
       begin
          break;
       end;
    end;

    result := SortedTrackList;
end;

function GetSlope(Track: IPCB_Track, var Slope: Double): Boolean;
begin
    result := True;
    if Track.x2 - Track.x1 = 0 then
    begin
        result := False;
        exit;
    end;
    Slope := (Track.y2 - Track.y1)/(Track.x2 - Track.x1);
end;

// Finds where Track and PrevTrack meet by taking the CLOSEST pair of
// endpoints. Returns which pair it is: 0 = Track start meets PrevTrack start,
// 1 = Track start meets PrevTrack end, 2 = Track end meets PrevTrack start,
// 3 = Track end meets PrevTrack end, or -1 if the tracks do not touch
// (closest ends more than 0.1 mil apart). The caller reads the coordinates
// off the tracks from that code.
// Two earlier approaches both failed here: exact equality missed corners
// where the script had shortened a track by a unit or two, and "first
// endpoint pair within a tolerance" picked the wrong end of very short
// tracks, turning a cancelling pair of turns into a 180 degree error.
// A version that handed the coordinates back through six var parameters
// produced garbage angles at runtime, so this deliberately returns a single
// value instead.
function MatchTrackEnds(Track: IPCB_Track, PrevTrack: IPCB_Track): Integer;
var
    k, bestK           : Integer;
    tx, ty, px, py     : Integer;
    d, best            : Integer;
begin
    bestK := -1;
    best := 0;
    for k := 0 to 3 do
    begin
        if k < 2 then
        begin
            tx := Track.x1; ty := Track.y1;
        end
        else
        begin
            tx := Track.x2; ty := Track.y2;
        end;
        if (k = 0) or (k = 2) then
        begin
            px := PrevTrack.x1; py := PrevTrack.y1;
        end
        else
        begin
            px := PrevTrack.x2; py := PrevTrack.y2;
        end;
        // Manhattan distance on purpose. DelphiScript ignores declared types
        // and does integer arithmetic on integer values, so squaring a
        // coordinate difference (up to ~1e7 units) overflowed 32 bits and the
        // "closest" pair was chosen by garbage, giving non-45 degree corners.
        d := abs(tx - px) + abs(ty - py);
        if (bestK < 0) or (d < best) then
        begin
            best := d;
            bestK := k;
        end;
    end;

    // Closest ends still more than 0.1 mil apart: the tracks do not meet
    if best > 1000 then bestK := -1;
    result := bestK;
end;

function GetCoordFromLocation(Track: IPCB_Track, PrevTrack: IPCB_Track, Location:String, var x: Integer, var y: Integer);
var
    x_cent, y_cent, x_beg, y_beg, x_end, y_end: Integer;
    k: Integer;
begin
    // Which ends meet (see MatchTrackEnds); not touching falls back to the
    // tracks' own geometry rather than leaving the coordinates unset
    k := MatchTrackEnds(Track, PrevTrack);
    if (k = 0) or (k = 1) or (k < 0) then
    begin
        x_cent := Track.x1; y_cent := Track.y1;
        x_end := Track.x2; y_end := Track.y2;
    end
    else
    begin
        x_cent := Track.x2; y_cent := Track.y2;
        x_end := Track.x1; y_end := Track.y1;
    end;
    if (k = 1) or (k = 3) then
    begin
        x_beg := PrevTrack.x1; y_beg := PrevTrack.y1;
    end
    else
    begin
        x_beg := PrevTrack.x2; y_beg := PrevTrack.y2;
    end;

    if LowerCase(Location) = 'begin' then
    begin
        x := x_beg; y := y_beg;
    end
    else if LowerCase(Location) = 'end' then
    begin
        x := x_end; y := y_end;
    end
    else // Center
    begin
        x := x_cent; y := y_cent;
    end;
end;

function SameTrack(Track1: IPCB_Track, Track2: IPCB_Track): Boolean;
begin
    result := False;
    if (((Track1.x1 = Track2.x1) and (Track1.y1 = Track2.y1)) and
       ((Track1.x2 = Track2.x2) and (Track1.y2 = Track2.y2))) or
       (((Track1.x2 = Track2.x1) and (Track1.y2 = Track2.y1)) and
       ((Track1.x1 = Track2.x2) and (Track1.y1 = Track2.y2))) then
    begin
        result := True;
    end;
end;

// Signed angle between PrevTrack and Track at the corner they share, in
// degrees: 0 for collinear tracks, +/-45 for a 45 degree corner, +/-90 for a
// square corner. Independent of which way either track happened to be drawn.
function GetAngleBetweenTracks(Track: IPCB_Track, PrevTrack: IPCB_Track): Double;
var
    Angle, r1, r2: Double;
    x1, x2, y1, y2, px2, py2: Integer;
    k: Integer;
begin
    result := 0;

    // The pairing step can list the same track twice; that is not a corner
    if SameTrack(Track, PrevTrack) then exit;

    // Tracks that do not meet have no corner between them
    k := MatchTrackEnds(Track, PrevTrack);
    if k < 0 then exit;

    // (x1,y1) = the shared corner, (x2,y2) = far end of Track,
    // (px2,py2) = far end of PrevTrack
    if k < 2 then
    begin
        x1 := Track.x1; y1 := Track.y1;
        x2 := Track.x2; y2 := Track.y2;
    end
    else
    begin
        x1 := Track.x2; y1 := Track.y2;
        x2 := Track.x1; y2 := Track.y1;
    end;
    if (k = 1) or (k = 3) then
    begin
        px2 := PrevTrack.x1; py2 := PrevTrack.y1;
    end
    else
    begin
        px2 := PrevTrack.x2; py2 := PrevTrack.y2;
    end;

    // Direction of travel through the shared point for each track. Using the
    // shared point makes this independent of which way each track was drawn.
    // The old code used the drawn direction for diagonal tracks next to
    // vertical ones, so the sign of those turns depended on drawing direction
    // and left/right turns cancelled wrongly; it also folded the result with
    // "mod 90", which threw away 90 degree corners entirely.
    r1 := RadToDeg(ArcTan2(y2 - y1, x2 - x1));      // this track, away from the corner
    r2 := RadToDeg(ArcTan2(y1 - py2, x1 - px2));    // previous track, into the corner

    Angle := r2 - r1;
    while Angle > 180 do Angle := Angle - 360;
    while Angle <= -180 do Angle := Angle + 360;
    result := Angle;
end;

function GetTrackRotationDelta(TrackList: TInterfaceList): Double;
var
   Rotation, PrevRotation, RotationDelta, TotalRotation: Double;
   i: Integer;
   trk: IPCB_Track;
   Sign: Double;
begin
   TotalRotation := 0;
   for i:=1 to TrackList.Count-1 do
   begin
       Rotation := GetAngleBetweenTracks(TrackList[i], TrackList[i-1]);
       TotalRotation := TotalRotation + Rotation;
   end;
   result := TotalRotation;
end;

function GetPairedTracksOnly(gap: Double, TrackList1: TInterfaceList, TrackList2: TInterfaceList, var Diff1: TInterfaceList, var Diff2: TInterfaceList);
var
    i, j: Integer;
    trk1, trk2: IPCB_Track;
    rot1, rot2, dist, gapTol, rotTol, rotDiff: Double;
begin
    Diff1 := TInterfaceList.Create; Diff2 := TInterfaceList.Create;

    // Routed gaps and 45 degree segments are rarely bit-exact, so compare with
    // a little slop instead of exact equality. Exact matching dropped tracks on
    // one side only, so the two bend totals disagreed and the run aborted with
    // "Error getting differential pair bend".
    gapTol := 0.5;                                   // mils
    if gap * 0.1 > gapTol then gapTol := gap * 0.1;
    rotTol := 1.0;                                   // degrees

    for i:=0 to TrackList1.Count - 1 do
    begin
        trk1 := TrackList1[i];
        rot1 := GetTrackRotation(trk1, False);
        for j:=0 to TrackList2.Count-1 do
        begin
            trk2 := TrackList2[j];
            dist := CoordToMils(Board.PrimPrimDistance(trk1, trk2));
            if abs(dist - gap) <= gapTol then
            begin
                rot2 := GetTrackRotation(trk2, False);
                // Parallel means same direction or exactly opposite (a track
                // drawn right-to-left is still parallel to one drawn left-to-right)
                rotDiff := abs(rot1 - rot2);
                if rotDiff > 180 then rotDiff := 360 - rotDiff;
                if (rotDiff <= rotTol) or (abs(rotDiff - 180) <= rotTol) then
                begin
                    Diff1.Add(trk1); Diff2.Add(trk2);
                end;
            end;
        end;
    end;
end;

// The part of TrackList (a sorted run) from the first track that has a partner
// in Paired to the last one, keeping every track in between
function TrimToPairedRegion(TrackList: TInterfaceList, Paired: TInterfaceList): TInterfaceList;
var
    i, first, last: Integer;
begin
    result := TInterfaceList.Create;
    first := -1;
    last := -1;
    for i := 0 to TrackList.Count - 1 do
    begin
        if Paired.IndexOf(TrackList[i]) >= 0 then
        begin
            if first < 0 then first := i;
            last := i;
        end;
    end;
    if first < 0 then exit;
    for i := first to last do result.Add(TrackList[i]);
end;

// Total bend of one run of the pair, measured over the stretch where the two
// nets run parallel at the pair gap. Returns -1 when the two sides disagree or
// when no tracks pair up at all; Bend1, Bend2 and PairedCount let the caller
// say why.
function GetDiffPairBend(TrackList1: TInterfaceList, TrackList2: TInterfaceList, gap: Double, var Bend1: Double, var Bend2: Double, var PairedCount: Integer) : Double;
var
    Diff1, Diff2, Region1, Region2: TInterfaceList;
begin
   GetPairedTracksOnly(gap, TrackList1, TrackList2, Diff1, Diff2);
   PairedCount := Diff1.Count;

   // Sum the turns over the whole run between the first and last paired
   // tracks, not just over the paired tracks themselves. A corner whose
   // diagonal sits at a slightly different spacing (a pitch change, an
   // existing bump) is still a corner; summing only the paired tracks skipped
   // those corners and under-counted the bend.
   Region1 := TrimToPairedRegion(TrackList1, Diff1);
   Region2 := TrimToPairedRegion(TrackList2, Diff2);
   Bend1 := GetTrackRotationDelta(Region1);
   Bend2 := GetTrackRotationDelta(Region2);
   Region1.Free;
   Region2.Free;

   if PairedCount = 0 then
   begin
       result := -1;
       exit;
   end;

   // Both sides are sums of 45/90 degree steps, so anything under a degree
   // apart is numerical noise rather than a real disagreement
   if abs(Bend1 - Bend2) < 1 then
       result := Bend1
   else
       result := -1;
end;

function GetTrackLength(TrackList: TInterfaceList) : Double;
var
    trk: IPCB_Track;
    i, trkLen: Integer;
    segLen: Double;
begin
   trkLen := 0; segLen := 0;

   for i := 0 to TrackList.Count - 1 do
   begin
       trk := TrackList[i];
       trkLen := trk.GetState_Length();
       segLen := segLen + CoordToMils(trkLen);
   end;

   result := segLen;
end;

function GetClosestDiffPair(Track: IPCB_Track, TrackList: TInterfaceList): IPCB_Track;
var
    trk, ClosestTrack: IPCB_Track;
    i, minDist: Integer;
    ClosestTracks: TInterfaceList;
    rot, rotClosest, minRot: Double;
begin
    for i:=0 to TrackList.Count -1 do
    begin
        trk := TrackList[i];

        if (i=0) or (Board.PrimPrimDistance(Track, trk) < minDist) then
        begin
           minDist := Board.PrimPrimDistance(Track, trk);
        end;
    end;

    ClosestTracks := TInterfaceList.Create;
    for i:=0 to TrackList.Count -1 do
    begin
        trk := TrackList[i];
        if Board.PrimPrimDistance(Track, trk) = minDist then
        begin
            ClosestTracks.Add(trk);
        end;
    end;

    if ClosestTracks.Count = 1 then
    begin
        ClosestTrack := ClosestTracks[0];
    end
    else if ClosestTracks.Count > 1 then
    begin
        rot := GetTrackRotation(Track, False);
        for i:=0 to ClosestTracks.Count-1 do
        begin
            trk := ClosestTracks[i];
            rotClosest := GetTrackRotation(trk, False);
            if (i=0) or (abs(rot - rotClosest) < minRot) then
            begin
                minRot := abs(rot - rotClosest);
                ClosestTrack := ClosestTracks[i];
            end;
        end;
    end
    else
    begin
        result := nil;
        exit;
    end;

    result := ClosestTrack;
end;

function GetClosestDiffPairDistance(Track: IPCB_Track, TrackList: TInterfaceList): Integer;
var
    trk, ClosestTrack: IPCB_Track;
begin
    ClosestTrack := GetClosestDiffPair(Track, TrackList);
    result := Board.PrimPrimDistance(Track, ClosestTrack);
end;

function GetNextLargest(NumberList: TList): Integer;
var
    i, val, minVal: Integer;
begin
    for i:=0 to NumberList.Count - 1 do
    begin
        val := NumberList.Items[i];
        if (i=0) or (val < minVal) then
        begin
            minVal := NumberList.Items[i];
        end;
    end;
    result := minVal;
end;

function SortNumberList(NumberList: TList): TList;
var
    nextNumber: Double;
    sorted: TList;
begin
    sorted := TList.Create;
    while NumberList.Count > 0 do
    begin
        nextNumber := GetNextLargest(NumberList);
        sorted.Add(nextNumber);
        NumberList.Remove(nextNumber);
    end;
    result := sorted;
end;

function GetDiffPairGap(TrackList1: TInterfaceList, TrackList2: TInterfaceList) : Double;
var
    i: Integer;
    GapList: TList;
    val: Double;
begin
   GapList := TList.Create;

   for i := 0 to TrackList1.Count - 1 do
   begin
      GapList.Add(GetClosestDiffPairDistance(TrackList1[i], TrackList2));
   end;

   GapList := SortNumberList(GapList);

   // Get median value
   result := CoordToMils(GapList[int(GapList.Count/2)]);
end;

function TrackClearanceGood(Track: IPCB_Track, minClearance: Integer, MatchingNet: String): Boolean;
const
    FILTER_PAD = 5; // mils
var
    Iterator: IPCB_SpatialIterator;
    Rect : TCoordRect;
    pad : Integer;
    Obj: IPCB_ObjectClass;
begin
    result := True;

    pad := MilsToCoord(FILTER_PAD);
    Rect := Track.BoundingRectangle;

    Iterator := Board.SpatialIterator_Create;
    Iterator.AddFilter_ObjectSet(MkSet(eViaObject, ePadObject, eTrackObject));
    Iterator.AddFilter_LayerSet(MkSet(eMultiLayer, Track.Layer));
    Iterator.AddFilter_Area(Rect.Left - pad, Rect.Bottom - pad, Rect.Right + pad, Rect.Top + pad);

    Obj := Iterator.FirstPCBObject;
    while Obj <> nil do
    begin
        if (Obj.ObjectId = eTrackObject) and ((Obj.Net.Name = Track.Net.Name) or (Obj.Net.Name = MatchingNet)) then
        begin
            Obj := Iterator.NextPCBObject;
            continue;
        end;

        if Board.PrimPrimDistance(Track, Obj) < minClearance then
        begin
            result := False;
            exit;
        end;
        Obj := Iterator.NextPCBObject;
    end;
    Board.SpatialIterator_Destroy(Iterator);
end;

function AddTrackToPCB(Track: IPCB_Track);
begin
    Board.AddPCBObject(Track);

    // A new object must be announced to the board with a registration message
    // (Begin/EndModify is for objects that are already on the board). Without
    // it Altium's net data never learned about the bump tracks, so the PCB
    // panel Signal Length and the Matched Length rule stayed stale until
    // something else (an undo/redo) forced a rebuild.
    PCBServer.SendMessageToRobots(Board.I_ObjectAddress, c_Broadcast, PCBM_BoardRegisteration, Track.I_ObjectAddress);
end;

// Creates one bump segment from (ax,ay) to (qx,qy), given in mils, copying
// width, layer and net from Template, and adds it to the board
function NewBumpSegment(Template: IPCB_Track, ax: Double, ay: Double, qx: Double, qy: Double): IPCB_Track;
var
    Seg: IPCB_Track;
begin
    Seg := CopyTrack(Template);
    Seg.x1 := MilsToCoord(ax);
    Seg.y1 := MilsToCoord(ay);
    Seg.x2 := MilsToCoord(qx);
    Seg.y2 := MilsToCoord(qy);
    AddTrackToPCB(Seg);
    result := Seg;
end;

// Which side of Track the partner net runs on: +1 = left of the x1->x2
// direction, -1 = right, 0 = unknown. Uses the closest partner track that is
// PARALLEL to Track. Simply taking the closest partner track went wrong at
// corners: there the partner's perpendicular track is exactly as close as its
// parallel one, and its midpoint lies on the wrong side of the line, which
// sent one bump into the partner net.
function PartnerSide(Track: IPCB_Track, MatchingTrackList: TInterfaceList): Integer;
var
    i: Integer;
    trk, Best: IPCB_Track;
    ux, uy, vx, vy, lenU, lenV, cosang, cross, mx, my, p0x, p0y: Double;
    dist, bestDist: Integer;
begin
    result := 0;
    p0x := CoordToMils(Track.x1);
    p0y := CoordToMils(Track.y1);
    ux := CoordToMils(Track.x2) - p0x;
    uy := CoordToMils(Track.y2) - p0y;
    lenU := Sqrt(ux*ux + uy*uy);
    if lenU < 0.01 then exit;
    ux := ux / lenU;
    uy := uy / lenU;

    Best := nil;
    bestDist := 0;
    for i := 0 to MatchingTrackList.Count - 1 do
    begin
        trk := MatchingTrackList[i];
        vx := CoordToMils(trk.x2) - CoordToMils(trk.x1);
        vy := CoordToMils(trk.y2) - CoordToMils(trk.y1);
        lenV := Sqrt(vx*vx + vy*vy);
        if lenV < 0.01 then continue;
        cosang := abs(ux*vx + uy*vy) / lenV;      // |cos| of the angle between them
        if cosang < 0.999 then continue;          // not parallel (more than ~2.5 degrees off)
        dist := Board.PrimPrimDistance(Track, trk);
        if (Best = nil) or (dist < bestDist) then
        begin
            Best := trk;
            bestDist := dist;
        end;
    end;

    // No parallel partner track at all: fall back to the closest of any angle
    if Best = nil then Best := GetClosestDiffPair(Track, MatchingTrackList);
    if Best = nil then exit;

    mx := (CoordToMils(Best.x1) + CoordToMils(Best.x2)) / 2;
    my := (CoordToMils(Best.y1) + CoordToMils(Best.y2)) / 2;
    cross := ux * (my - p0y) - uy * (mx - p0x);
    if cross > 0 then result := 1
    else if cross < 0 then result := -1;
end;

function AddBumpToTrack(MatchingTrackList: TInterfaceList, gap: Double, var Track: IPCB_Track): Boolean;
const
    MIN_OTHER_OBJ_CLEARANCE = 4;
var
    side_len, run_len, flatLen, len, sideStep : Double;
    ux, uy, nx, ny : Double;
    p0x, p0y, p1x, p1y, p2x, p2y, p3x, p3y, p4x, p4y : Double;
    Bump_Segment: IPCB_Track;
    i, j, x, y: Integer;
    TrksAdded: TInterfaceList;
begin
   result := True;
   TrksAdded := TInterfaceList.Create;

   CalculateBump(CoordToMils(Track.Width), gap, side_len, run_len);
   flatLen := 2*run_len + 2*(side_len/sqrt(2));

   // All geometry in mils (floats): integer coordinate maths overflows in
   // DelphiScript. The bump is built from the track's x1,y1 end towards x2,y2.
   p0x := CoordToMils(Track.x1);
   p0y := CoordToMils(Track.y1);
   ux := CoordToMils(Track.x2) - p0x;
   uy := CoordToMils(Track.y2) - p0y;
   len := Sqrt(ux*ux + uy*uy);
   if len < 0.01 then
   begin
       result := False;
       TrksAdded.Free;
       exit;
   end;
   ux := ux / len;
   uy := uy / len;

   // Bump AWAY from the partner net: take the normal opposite to the side the
   // partner runs on (see PartnerSide). The original code rotated a copy by
   // 45 degrees, tested clearance, rotated it back by 90 and, if it looked
   // disconnected, flipped it 180 again; on vertical tracks that last flip
   // sent the bump into the partner track and shorted the pair.
   nx := -uy;
   ny := ux;                                   // left-hand normal
   if PartnerSide(Track, MatchingTrackList) > 0 then
   begin
       nx := uy;                               // partner is on the left: go right
       ny := -ux;
   end;

   // Lead-in flat, 45 degree side, top flat, 45 degree side back to the line
   sideStep := side_len / Sqrt(2);
   p1x := p0x + ux * run_len;             p1y := p0y + uy * run_len;
   p2x := p1x + (ux + nx) * sideStep;     p2y := p1y + (uy + ny) * sideStep;
   p3x := p2x + ux * run_len;             p3y := p2y + uy * run_len;
   p4x := p3x + (ux - nx) * sideStep;     p4y := p3y + (uy - ny) * sideStep;

   TrksAdded.Add(NewBumpSegment(Track, p0x, p0y, p1x, p1y));
   TrksAdded.Add(NewBumpSegment(Track, p1x, p1y, p2x, p2y));
   TrksAdded.Add(NewBumpSegment(Track, p2x, p2y, p3x, p3y));
   TrksAdded.Add(NewBumpSegment(Track, p3x, p3y, p4x, p4y));

   x := MilsToCoord(p4x);
   y := MilsToCoord(p4y);

   // Verify Bump Clearances, Skip first track
   for i:=1 to TrksAdded.Count - 1 do
   begin
       if not TrackClearanceGood(TrksAdded[i], MilsToCoord(MIN_OTHER_OBJ_CLEARANCE), MatchingTrackList[0].Net.Name) then
       begin
           result := False;
           for j:=0 to TrksAdded.Count - 1 do
           begin
               Board.RemovePCBObject(TrksAdded[j]);
           end;

           // No room for a bump here: lay a plain flat track over the same
           // stretch so the loop can move on
           Bump_Segment := CopyTrack(Track);
           Bump_Segment.SetState_Length(MilsToCoord(flatLen));
           AddTrackToPCB(Bump_Segment);
           break;
       end;
   end;

   // Update original track so it doesn't overlap new bump
   PCBServer.SendMessageToRobots(Track.I_ObjectAddress, c_Broadcast, PCBM_BeginModify , c_NoEventData);
   Track.SetState_Length(Track.GetState_Length() - MilsToCoord(flatLen));
   Track.MoveToXY(x, y);
   PCBServer.SendMessageToRobots(Track.I_ObjectAddress, c_Broadcast, PCBM_EndModify , c_NoEventData);
   TrksAdded.Free;
end;

function CompareRouteDistUpToTrack(Track: IPCB_Track, ShortList: TInterfaceList, LongList: TInterfaceList): Double;
var
    i: Integer;
    ClosestTrack: IPCB_Track;
    NewTrackList: TInterfaceList;
    shortLen, longLen: Double;
begin
    NewTrackList := TInterfaceList.Create;

    ClosestTrack := GetClosestDiffPair(Track, LongList);
    if ClosestTrack = nil then
    begin
        result := -1;
        exit;
    end;

    // Short Track Length
    for i:=0 to ShortList.Count - 1 do
    begin
        NewTrackList.Add(ShortList[i]);
        if ShortList[i] = Track then break;
    end;
    shortLen := GetTrackLength(NewTrackList);
    NewTrackList.Clear;

    // Long Track Length
    for i:=0 to LongList.Count - 1 do
    begin
        NewTrackList.Add(LongList[i]);
        if LongList[i] = ClosestTrack then break;
    end;
    longLen := GetTrackLength(NewTrackList);

    result := abs(longLen - shortLen);
end;

function SortTracksByLengthOffset(ShortList: TInterfaceList, LongList: TInterfaceList):TInterfaceList;
var
    i, j:Integer;
    NextLargestTrack: IPCB_Track;
    DistanceDelta, largest: Double;
    NewTracks, TrackList: TInterfaceList;
begin
    NewTracks := TInterfaceList.Create;
    TrackList := CopyList(ShortList, False);

    while TrackList.Count > 0 do
    begin
    largest := 0;
    for i:=0 to TrackList.Count - 1 do
    begin
        DistanceDelta := CompareRouteDistUpToTrack(TrackList[i], ShortList, LongList);
        if (i=0) or (DistanceDelta > largest) then
        begin
            largest := DistanceDelta;
            NextLargestTrack := TrackList[i];
        end;
    end;
    NewTracks.Add(NextLargestTrack);
    TrackList.Remove(NextLargestTrack);
    end;

    result := NewTracks;
end;

function GetTracksAroundBends(TrackList: TInterfaceList): TInterfaceList;
var
    i: Integer;
    PrevTrack, CurTrack, NextTrack : IPCB_Track;
    angle: Double;
    NewTrackList: TInterfaceList;
    keepIdx: TStringList;
begin
    NewTrackList := TInterfaceList.Create;

    keepIdx := TStringList.Create;
    keepIdx.Sorted := True;
    keepIdx.Duplicates := dupIgnore;

    angle := 0;
    for i:=1 to TrackList.Count - 2 do
    begin
         PrevTrack := TrackList[i-1];
         CurTrack := TrackList[i];
         NextTrack := TrackList[i+1];

         angle := GetAngleBetweenTracks(CurTrack, PrevTrack);
         angle := angle + GetAngleBetweenTracks(NextTrack, CurTrack);

         if abs(angle) >= 45 then
         begin
             keepIdx.Add(IntToStr(i-1));
             keepIdx.Add(IntToStr(i));
             keepIdx.Add(IntToStr(i+1));
         end;
    end;

    for i:=0 to keepIdx.Count-1 do
    begin
        NewTrackList.Add(TrackList[StrToInt(keepIdx[i])]);
    end;
    result := NewTrackList;
end;

// The connected run of Tracks2 (all partner-net tracks on the layer) that runs
// alongside Run1: the run containing the partner track closest to the middle
// of Run1. Tracks2 itself is left untouched.
function GetRunAlongside(Run1: TInterfaceList, Tracks2: TInterfaceList): TInterfaceList;
var
    Ordered: TInterfaceList;
    Nearest: IPCB_Track;
    i: Integer;
begin
    result := TInterfaceList.Create;
    if (Run1.Count = 0) or (Tracks2.Count = 0) then exit;

    Nearest := GetClosestDiffPair(Run1[Run1.Count div 2], Tracks2);
    if Nearest = nil then exit;

    // SortTrackList walks the run containing the first track it is given
    Ordered := TInterfaceList.Create;
    Ordered.Add(Nearest);
    for i := 0 to Tracks2.Count - 1 do
    begin
        if Tracks2[i] <> Nearest then Ordered.Add(Tracks2[i]);
    end;
    result := SortTrackList(Ordered);
    Ordered.Free;
end;

function GetPairNet(Track: IPCB_Track, TrackList: TInterfaceList): String;
var
    trk: IPCB_Track;
    i, j, dist, minDist: Integer;
    pairNet: String;
begin
    j:=0;
    for i := 0 to TrackList.Count - 1 do
    begin
        trk := TrackList[i];
        if trk.Net.Name <> Track.Net.Name then
        begin
            dist := Board.PrimPrimDistance(Track, trk);
            if (j=0) or (dist < minDist) then
            begin
                minDist := dist;
                pairNet := trk.Net.Name;
            end;
            Inc(j);
        end;
    end;

    result := pairNet;
end;

function FilterTrackList(TrackList: TInterfaceList, NetName: String, LayerName: String): TInterfaceList;
var
    FilteredList: TInterfaceList;
    i: Integer;
    trk: IPCB_Track;
begin
    FilteredList := TInterfaceList.Create;
    for i:=0 to TrackList.Count - 1 do
    begin
        trk := TrackList[i];
        if ((NetName = '') or (trk.Net.Name = NetName)) and ((LayerName = '') or (trk.Layer = String2Layer(LayerName))) then FilteredList.Add(trk);
    end;
    result := FilteredList;
end;

function GetLayersFromTrackList(TrackList: TInterfaceList, NetName: String): TStringList;
var
    LayerList: TStringList;
    i: Integer;
    trk: IPCB_Track;
begin
    LayerList := TStringList.Create;
    LayerList.Duplicates := dupIgnore; // Ignore duplicates
    LayerList.Sorted := True;

    for i:=0 to TrackList.Count - 1 do
    begin
        trk := TrackList[i];
        if ((trk.Net.Name = NetName) or (NetName = '')) then
        begin
            LayerList.Add(Layer2String(trk.Layer));
        end;
    end;
    result := LayerList;
end;

function GetLayerCountFromTrackList(TrackList: TInterfaceList): Integer;
var
    LayerList: TStringList;
begin
    LayerList := GetLayersFromTrackList(TrackList, '');
    result := LayerList.Count;
end;

// Gets all newly added tracks for tracklist on layer with the same net
function UpdateTrackList(NetName: String, LayerName: String): TInterfaceList;
const
    FILTER_PAD = 2;
var
    i, pad:Integer;
    trk, trk2: IPCB_Track;
    Iterator      : IPCB_BoardIterator;
    Rect : TCoordRect;
    NewTrackList: TInterfaceList;
begin
    NewTrackList := TInterfaceList.Create;

    Iterator        := Board.BoardIterator_Create;
    Iterator.AddFilter_ObjectSet(MkSet(eTrackObject, eArcObject));
    Iterator.AddFilter_LayerSet(MkSet(String2Layer(LayerName)));
    Iterator.AddFilter_Method(eProcessAll);

    trk := Iterator.FirstPCBObject;
    While (trk <> Nil) Do
    Begin
        if (trk.Layer = String2Layer(LayerName)) and (trk.Net <> nil) and (trk.Net.Name = NetName) then
        begin
           NewTrackList.Add(trk);
        end;
        trk := Iterator.NextPCBObject;
    End;
    Board.BoardIterator_Destroy(Iterator);

    result := NewTrackList;
end;

function GetDiffPairList(NetList: TStringList): TInterfaceList;
var
    i:Integer;
    Iterator      : IPCB_BoardIterator;
    diff: IPCB_DifferentialPair;
    layerName, diffName, NetPos, NetNeg, Test1, Test2: String;
    IsSelected: Boolean;
    DiffList : TInterfaceList;
begin
    Iterator        := Board.BoardIterator_Create;
    Iterator.AddFilter_ObjectSet(MkSet(eDifferentialPairObject));
    Iterator.AddFilter_LayerSet(AllLayers);
    Iterator.AddFilter_Method(eProcessAll);

    DiffList := TInterfaceList.Create;

    i:=0;
    diff := Iterator.FirstPCBObject;
    While (diff <> Nil) Do
    Begin

        if (diff.PositiveNet = Nil) Or ((diff.NegativeNet = Nil)) then
        begin
            diff := Iterator.NextPCBObject;
            continue;
        end;
        NetPos := diff.PositiveNet.Name;
        NetNeg := diff.NegativeNet.Name;

        if (NetList.IndexOf(NetPos) >= 0) or (NetList.IndexOf(NetNeg) >= 0) then
        begin
            DiffList.Add(diff);
        end;

        Inc(i);
        diff := Iterator.NextPCBObject;
    End;
    Board.BoardIterator_Destroy(Iterator);
    result := DiffList;
end;

function GetDiffPair(NetName: String, DiffList: TInterfaceList, var MatchingNet: String): IPCB_DifferentialPair;
var
    i: Integer;
    diff: IPCB_DifferentialPair;
    NetPos, NetNeg: String;
begin
    for i:=0 to DiffList.Count - 1 do
    begin
        diff := DiffList[i];
        NetPos := diff.PositiveNet.Name;
        NetNeg := diff.NegativeNet.Name;
        if (NetName = NetPos) or (NetName = NetNeg) then
        begin
            // Get matching net
            MatchingNet := NetNeg;
            if NetName = NetNeg then MatchingNet := NetPos;

            result := diff;
            exit;
        end;
    end;
end;

function GetDiffPairRuleList(Board:IPCB_Board): TInterfaceList;
var
    Iterator      : IPCB_BoardIterator;
    rule: IPCB_Rule;
    DiffPairRules: TInterfaceList;
begin
    DiffPairRules := TInterfaceList.Create;

    Iterator        := Board.BoardIterator_Create;
    Iterator.AddFilter_ObjectSet(MkSet(eRuleObject));
    Iterator.AddFilter_LayerSet(AllLayers);
    Iterator.AddFilter_Method(eProcessAll);

    rule := Iterator.FirstPCBObject;
    While (rule <> Nil) Do
    Begin
        if rule.RuleKind = eRule_DifferentialPairsRouting then
        begin
           DiffPairRules.Add(rule);
        end;
        rule := Iterator.NextPCBObject;
    End;
    Board.BoardIterator_Destroy(Iterator);

    result := DiffPairRules;
end;

function GetDiffPairRuleForTrack(RuleList: TInterfaceList, Track: IPCB_Track): IPCB_Rule;
var
    i: Integer;
    rule: IPCB_Rule;
begin
    for i:=0 to RuleList.Count-1 do
    begin
        rule := RuleList[i];
        if rule.Scope1Includes(Track) then
        begin
            result := rule;
            exit;
        end;
    end
end;

// Selects all tracks on layer if only one layer was selected. Selects all on multilayer if multiple layers were selected
// Every track on the board belonging to one of the given nets (all nets when
// Nets is nil), skipping micro-segments. This replaces the old SelectAllTracks,
// which grew the user's selection with repeated PCB:SelectNext calls until the
// selected count stopped changing: that could wander into a neighbouring net
// (it jumped from RBI-CAM1-D0 to HDMI0-D2), never settle, and give up with
// "Timeout Exiting". It also leaves the user's selection untouched.
function GetTracksOfNets(Nets: TStringList): TInterfaceList;
var
    Iterator  : IPCB_BoardIterator;
    trk       : IPCB_Track;
    TrackList : TInterfaceList;
begin
    TrackList := TInterfaceList.Create;

    Iterator := Board.BoardIterator_Create;
    Iterator.AddFilter_ObjectSet(MkSet(eTrackObject));
    Iterator.AddFilter_AllLayers;
    Iterator.AddFilter_Method(eProcessAll);

    trk := Iterator.FirstPCBObject;
    while trk <> nil do
    begin
        if (trk.Net <> nil) and (trk.GetState_Length >= 2000) then   // skip micro-segments (0.2 mil)
        begin
            if (Nets = nil) or (Nets.IndexOf(trk.Net.Name) >= 0) then
                TrackList.Add(trk);
        end;
        trk := Iterator.NextPCBObject;
    end;
    Board.BoardIterator_Destroy(Iterator);

    result := TrackList;
end;

// Number formatted to two decimals for messages (FloatToStr alone prints
// single-precision noise like 7.85000038146973)
function Fmt2(v: Double): String;
begin
    result := FloatToStr(Round(v * 100) / 100);
end;

// The gap the two runs are actually routed at on this layer, in mils: the
// smallest edge-to-edge distance between any parallel, overlapping pair of
// tracks. Returns -1 if the two nets never run side by side (e.g. single
// escape stubs). Used in preference to the rule's preferred gap, which does
// not match escape regions or a rule edited after routing.
function MeasureDiffPairGap(TrackList1: TInterfaceList, TrackList2: TInterfaceList): Double;
var
    i, j: Integer;
    t1, t2: IPCB_Track;
    ux, uy, vx, vy, lenU, lenV, cosang, d: Double;
    p1, p2, lo, hi, ox, oy: Double;
    found: Boolean;
begin
    result := -1;
    found := False;
    for i := 0 to TrackList1.Count - 1 do
    begin
        t1 := TrackList1[i];
        ux := CoordToMils(t1.x2) - CoordToMils(t1.x1);
        uy := CoordToMils(t1.y2) - CoordToMils(t1.y1);
        lenU := Sqrt(ux*ux + uy*uy);
        if lenU < 0.01 then continue;
        ux := ux / lenU;
        uy := uy / lenU;
        for j := 0 to TrackList2.Count - 1 do
        begin
            t2 := TrackList2[j];
            vx := CoordToMils(t2.x2) - CoordToMils(t2.x1);
            vy := CoordToMils(t2.y2) - CoordToMils(t2.y1);
            lenV := Sqrt(vx*vx + vy*vy);
            if lenV < 0.01 then continue;
            cosang := abs(ux*vx + uy*vy) / lenV;
            if cosang < 0.999 then continue;                 // not parallel

            // Must overlap along the track direction, otherwise end-to-end
            // tracks on the same line would look like a tiny "gap"
            ox := CoordToMils(t2.x1) - CoordToMils(t1.x1);
            oy := CoordToMils(t2.y1) - CoordToMils(t1.y1);
            p1 := ox*ux + oy*uy;
            ox := CoordToMils(t2.x2) - CoordToMils(t1.x1);
            oy := CoordToMils(t2.y2) - CoordToMils(t1.y1);
            p2 := ox*ux + oy*uy;
            if p1 < p2 then
            begin
                lo := p1; hi := p2;
            end
            else
            begin
                lo := p2; hi := p1;
            end;
            if (hi <= 0) or (lo >= lenU) then continue;

            d := CoordToMils(Board.PrimPrimDistance(t1, t2));
            if (not found) or (d < result) then
            begin
                result := d;
                found := True;
            end;
        end;
    end;
end;

// Makes Altium recompute a net's cached lengths (the PCB panel Signal Length
// and what the Matched Length rule checks) after a script has changed its
// tracks. Interactive edits trigger this on their own; script edits do not,
// so the cached values stayed stale until an undo/redo forced a rebuild.
// Every mechanism the API exposes is used: connectivity invalidation, the
// connectivity graph (which is what the pad-to-pad signal path comes from)
// and the net's own rebuild.
procedure RefreshNetLengths(Net: IPCB_Net);
var
    Graph: IPCB_ConnectivityGraph;
begin
    if Net = nil then exit;
    Net.ConnectivelyInValidate;
    Board.ConnectivelyValidateNets;
    Graph := Board.GetCurrentConnectivityGraph;
    if Graph <> nil then Graph.RebuildNet(Net);
    Net.Rebuild;
end;

// Refreshes the cached lengths of every net touched by the selected tracks,
// arcs and vias. Run this on its own if lengths ever look stale after an
// edit; it changes nothing on the board.
procedure RefreshSelectedNetLengths;
var
    i: Integer;
    Prim: IPCB_Primitive;
    Nets: TInterfaceList;
begin
    Board := PCBServer.GetCurrentPCBBoard;
    if Board = nil then exit;

    // Collect each net once
    Nets := TInterfaceList.Create;
    for i := 0 to Board.SelectecObjectCount - 1 do
    begin
        Prim := Board.SelectecObject[i];
        if (Prim.ObjectId = eTrackObject) or (Prim.ObjectId = eArcObject) or (Prim.ObjectId = eViaObject) then
        begin
            if (Prim.Net <> nil) and (Nets.IndexOf(Prim.Net) < 0) then Nets.Add(Prim.Net);
        end;
    end;

    for i := 0 to Nets.Count - 1 do
        RefreshNetLengths(Nets[i]);

    Board.SetState_DocumentHasChanged;
    Board.ViewManager_FullUpdate;
    ShowMessage('Lengths refreshed for ' + IntToStr(Nets.Count) + ' net(s).');
    Nets.Free;
end;

function RunNoGUI;
const
   BUMPS_PER_45_DEG = 2;
   NEWLINECODE = #13#10;
   REPORT_LENGTHS = False;
   SMART_PLACE_DEFAULT = True;
var
   Arc      : IPCB_Arc;
   Track, Bump : IPCB_Track;
   gap, width: Double;
   i, layerCnt, layer_n, bmpChainCnt, bumpsNeeded, bumpsAdded: Integer;
   trkLen, trkLen2, trkBend : Double;
   NetList, LayerList : TStringList;
   shortLen, side_len, run_len, flat_len : Double;
   AllTracksList, TrackList1, TrackList2, ShortTrkList, LongTrkList, DiffList, RuleList: TInterfaceList;
   layerName, pairNet1, pairNet2, resultTrk1, resultTrk2, resultMsg: String;
   netIdx, pairedCnt: Integer;
   bend1, bend2, measuredGap: Double;
   SkipList, AllNets: TStringList;
   BoardTracks: TInterfaceList;
   Remaining1, LayerTracks2: TInterfaceList;
   StartTime, EndTime, DeltaTime: TDateTime;
   smart_place: Boolean;
   DiffPair: IPCB_DifferentialPair;
   DiffRule: IPCB_Rule;
begin
   Board := PCBServer.GetCurrentPCBBoard;
   if Board = nil then exit;

   RuleList := GetDiffPairRuleList(Board);

   StartTime := GetTime();

   if SmartPlace = nil then
   begin
       smart_place := SMART_PLACE_DEFAULT;
   end
   else
   begin
       smart_place := SmartPlace;
   end;

   ResultList := TStringList.Create;
   SkipList := TStringList.Create;   // layers/pairs skipped, reported once at the end
   resultMsg := '';

   NetList := TStringList.Create;
   NetList := GetSelectedNetList(Board);

   if NetList.Count = 0 then
   begin
       ShowMessage('No tracks selected. Please select differential pair tracks before running.');
       exit;
   end
   else if NetList.Count = 1 then
   begin
       ShowMessage('Only 1 track selected. Please select differential pair tracks before running.');
       exit;
   end;

   // Progress Bar
   if RunningGUI = True then
   begin
       ProgressBar1.Position := 1;
       ProgressBar1.Update;
       ProgressBar1.Max := Int(NetList.Count/2)+1;
   end;

   DiffList := GetDiffPairList(NetList);

   // Every track of the selected nets and of their diff pair partners, taken
   // straight from the board by net name (see GetTracksOfNets)
   AllNets := TStringList.Create;
   AllNets.Sorted := True;
   AllNets.Duplicates := dupIgnore;
   AllNets.AddStrings(NetList);
   for i := 0 to DiffList.Count - 1 do
   begin
       DiffPair := DiffList[i];
       AllNets.Add(DiffPair.PositiveNet.Name);
       AllNets.Add(DiffPair.NegativeNet.Name);
   end;
   AllTracksList := GetTracksOfNets(AllNets);
   AllNets.Free;

   // Iterate Nets
   while NetList.Count > 0 do
   begin
       pairNet1 := NetList.Get(0);
       DiffPair := GetDiffPair(pairNet1, DiffList, pairNet2);
       DiffList.Remove(DiffPair);

       LayerList := GetLayersFromTrackList(AllTracksList, pairNet1);
       
       // Iterate Layers
       for layer_n := 0 to LayerList.Count - 1 do
       begin
           layerName := LayerList.Get(layer_n);

           // Get track lists for given layer & net for each of the diff pair
           Remaining1 := FilterTrackList(AllTracksList, pairNet1, layerName);
           if pairNet2 = '' then
           begin
               // No diff pair object names a partner for this net: take the
               // nearest other net on the board as its partner and pull that
               // net's tracks in as well. Done once per pair, not per layer.
               BoardTracks := GetTracksOfNets(nil);
               pairNet2 := GetPairNet(Remaining1[0], BoardTracks);
               if pairNet2 <> '' then
               begin
                   for i := 0 to BoardTracks.Count - 1 do
                   begin
                       if BoardTracks[i].Net.Name = pairNet2 then AllTracksList.Add(BoardTracks[i]);
                   end;
               end;
               BoardTracks.Free;
           end;

           LayerTracks2 := FilterTrackList(AllTracksList, pairNet2, layerName);

           // Nothing to length-match if the partner net has no tracks on this
           // layer; skip it rather than indexing an empty list below
           if (pairNet2 = '') or (LayerTracks2.Count = 0) then
           begin
               if pairNet2 = '' then
                   SkipList.Add(pairNet1 + ': could not find its partner net.')
               else
                   SkipList.Add(pairNet1 + ' / ' + pairNet2 + ' on ' + layerName + ': no tracks found for ' + pairNet2 + '.');
               continue;
           end;

           // A net can have several separate runs on one layer (it leaves and
           // comes back through vias). The old code sorted one run and silently
           // dropped the rest, so their corners were never compensated. Handle
           // each connected run on its own: SortTrackList pulls one run out of
           // Remaining1 per call, and the matching partner run is found by
           // proximity.
           while Remaining1.Count > 0 do
           begin
           TrackList1 := SortTrackList(Remaining1);
           TrackList2 := GetRunAlongside(TrackList1, LayerTracks2);
           if TrackList2.Count = 0 then
           begin
               SkipList.Add(pairNet1 + ' / ' + pairNet2 + ' on ' + layerName + ': no ' + pairNet2 + ' tracks found next to one of the ' + pairNet1 + ' runs.');
               continue;
           end;

           // If the last track is closer than the first track, reverse order
           if Board.PrimPrimDistance(TrackList1[0], TrackList2[0]) > Board.PrimPrimDistance(TrackList1[0], TrackList2[TrackList2.Count-1]) then
           begin
              TrackList2 := CopyList(TrackList2, True); // Copy in reverse order
           end;

           // Width and gap from the diff pair routing rule, if one applies
           DiffRule := GetDiffPairRuleForTrack(RuleList, TrackList1[0]);
           if DiffRule <> nil then
           begin
               width := CoordToMils(DiffRule.PreferedWidth[TrackList1[0].Layer]);
               gap := CoordToMils(DiffRule.PreferedGap[TrackList1[0].Layer]);
           end
           else
           begin
               width := CoordToMils(TrackList1[0].Width);
               gap := -1;
           end;

           // Prefer the gap the pair is actually routed at on this layer:
           // escape regions run wider than the rule, and a rule edited after
           // routing does not match either. The rule value is only a fallback.
           measuredGap := MeasureDiffPairGap(TrackList1, TrackList2);
           if measuredGap < 0 then
           begin
               // The two nets never run side by side here (e.g. single escape
               // stubs), so there is no coupled length to compensate
               if (TrackList1.Count > 1) or (TrackList2.Count > 1) then
                   SkipList.Add(pairNet1 + ' / ' + pairNet2 + ' on ' + layerName + ': the two nets never run parallel on this layer, nothing to compensate.');
               continue;
           end;
           if (gap > 0) and (abs(measuredGap - gap) > 0.5) then
               SkipList.Add(pairNet1 + ' / ' + pairNet2 + ' on ' + layerName + ': routed at a ' + Fmt2(measuredGap) +
                            ' mil gap where the rule says ' + Fmt2(gap) + ' mils; used the routed gap.');
           gap := measuredGap;

           // Get overall bend on layer for diff pair. If it cannot be worked
           // out, skip this layer (and say why at the end) rather than abandon
           // every remaining pair and layer
           trkBend := GetDiffPairBend(TrackList1, TrackList2, gap, bend1, bend2, pairedCnt);
           if trkBend = -1 then
           begin
               if pairedCnt = 0 then
                   SkipList.Add(pairNet1 + ' / ' + pairNet2 + ' on ' + layerName + ': no tracks pair up at the ' + Fmt2(gap) +
                                ' mil gap, nothing to compensate.')
               else if abs(bend1 + bend2) < 1 then
                   SkipList.Add(pairNet1 + ' / ' + pairNet2 + ' on ' + layerName + ': the two sides bend in opposite directions (' +
                                Fmt2(bend1) + ' vs ' + Fmt2(bend2) + ' deg), a pitch change rather than a coupled bend; nothing to compensate.')
               else
                   SkipList.Add(pairNet1 + ' / ' + pairNet2 + ' on ' + layerName + ': the two sides bend by different amounts (' +
                                Fmt2(bend1) + ' vs ' + Fmt2(bend2) + ' deg). Try Route > Retrace Selected on the pair and run again.');
               continue;
           end;
           bumpsNeeded := Round(abs(trkBend)/45)*2; // Number of bumps to match length

           if bumpsNeeded > 0 then
           begin
           
               // Get shortest differential pair
               shortLen := GetTrackLength(TrackList1);
               ShortTrkList := CopyList(TrackList1, False);
               LongTrkList := CopyList(TrackList2, False);
               if GetTrackLength(TrackList2) < shortLen then
               begin
                   shortLen := GetTrackLength(TrackList2);
                   ShortTrkList := CopyList(TrackList2, False);
                   LongTrkList := CopyList(TrackList1, False);
               end;
               if shortLen = 0 then exit;

               //width := CoordToMils(TrackList1[0].Width);
               CalculateBump(width, gap, side_len, run_len);
               flat_len := 2*run_len + 2*(side_len/sqrt(2));

               if smart_place then
               begin
                   ShortTrkList := SortTracksByLengthOffset(ShortTrkList, LongTrkList);
               end;

               PCBServer.PreProcess;

               bumpsAdded := 0;
               i := 0;
               while (ShortTrkList.Count > 0) and (bumpsAdded < bumpsNeeded) do
               begin
                   Track := ShortTrkList[i];
                   trkLen := CoordToMils(Track.GetState_Length());

                   bmpChainCnt := 0;
                   while CoordToMils(Track.GetState_Length()) > flat_len+run_len do
                   begin
                       if AddBumpToTrack(LongTrkList, gap, Track) then
                       begin
                           Inc(bmpChainCnt);
                           Inc(bumpsAdded);
                       end;
                       if (bumpsAdded >= bumpsNeeded) or (bmpChainCnt >= BUMPS_PER_45_DEG) then break;
                   end;

                   if (CoordToMils(Track.GetState_Length()) <= flat_len+run_len) then ShortTrkList.Remove(Track);

                   Inc(i);
                   if i >= ShortTrkList.Count then i:=0;
               end;

               PCBServer.PostProcess;

               // Make both nets recompute their cached lengths now that their
               // tracks have changed (see RefreshNetLengths)
               RefreshNetLengths(TrackList1[0].Net);
               RefreshNetLengths(TrackList2[0].Net);

               // Get new lengths
               if REPORT_LENGTHS then
               begin
                   TrackList1 := UpdateTrackList(pairNet1, layerName);
                   TrackList2 := UpdateTrackList(pairNet2, layerName);
                   trkLen := GetTrackLength(TrackList1);
                   trkLen2 := GetTrackLength(TrackList2);
                   resultTrk1 := pairNet1+': '+FloatToStr(trkLen);
                   resultTrk2 := pairNet2+': '+FloatToStr(trkLen2);

                   ResultList.Add(layerName+' - '+resultTrk1+', '+resultTrk2+', Delta: '+FloatToStr(Round(abs(trkLen - trkLen2))));
               end
               else
               begin
                   ResultList.Add(pairNet1+';'+pairNet2+';'+layerName);
               end;
               
               ShortTrkList.Clear; LongTrkList.Clear;
           end; // End if bumpsNeeded > 0

           TrackList1.Clear; TrackList2.Clear;
           end; // End of runs on this layer
        end; // End For Loop
        
        // Remove both nets of the pair from the to-do list. pairNet1 is always
        // present (it was taken from NetList), but pairNet2 may not be: the
        // partner net is missing from NetList when only one side of the pair
        // was selected, or when it had to be found by proximity in GetPairNet.
        // Deleting at IndexOf = -1 raised "List index out of bounds (-1)".
        netIdx := NetList.IndexOf(pairNet1);
        if netIdx >= 0 then NetList.Delete(netIdx);
        netIdx := NetList.IndexOf(pairNet2);
        if netIdx >= 0 then NetList.Delete(netIdx);

        if RunningGUI then
        begin
            ProgressBar1.Position := ProgressBar1.Position + 1;
            ProgressBar1.Update;
        end;
        
   end; // End While

   // Final board-level pass so the PCB panel and the Matched Length rule see
   // the refreshed net lengths
   Board.ConnectivelyValidateNets;
   Board.SetState_DocumentHasChanged;
   Board.ViewManager_FullUpdate;

   EndTime := GetTime();
   DeltaTime := abs(EndTime - StartTime)*100000;

   // Create Show Message String
   if REPORT_LENGTHS then
   begin
       for i:=0 to ResultList.Count-1 do
       begin
           resultMsg := resultMsg + ResultList[i] + NEWLINECODE;
       end;
       ShowMessage(resultMsg);
   end;

   // One summary of anything worth knowing instead of a popup per layer
   if SkipList.Count > 0 then
   begin
       resultMsg := 'Notes from this run (' + IntToStr(SkipList.Count) + '):' + NEWLINECODE + NEWLINECODE;
       for i:=0 to SkipList.Count-1 do
       begin
           resultMsg := resultMsg + SkipList[i] + NEWLINECODE;
       end;
       ShowMessage(resultMsg);
   end;
   SkipList.Free;

   if not RunningGUI then ShowMessage('Script Complete.');
end;

Procedure RunGUI;
Begin
    // GUI Init
    btnGetReport.Visible := False;
    MemoReport.Enabled := False;
    MemoReport.Text := '';
    RunningGUI := True;

    // Open Form
    FormAddBumps.ShowModal;
    btnGetReport.Visible := True;
End;

procedure TFormAddBumps.btnRunClick(Sender: TObject);
var
    txtInt: Integer;
begin
    SmartPlace := cbSmartPlace.Checked;
    btnRun.Enabled := False;
    RunNoGUI;

    btnGetReport.Visible := True;
end;

procedure TFormAddBumps.btnGetReportClick(Sender: TObject);
const
    NEWLINECODE = #13#10;
    TABCODE = #9;
var
    i: Integer;
    ParseResult: TStringList;
    Net1, Net2, LayerName, ReportStr: String;
    TrackList1, TrackList2: TInterfaceList;
    trkLen1, trkLen2, delta: Double;
begin
   btnGetReport.Enabled := False;
   MemoReport.Enabled := True;
   TrackList1 := TInterfaceList.Create; TrackList2 := TInterfaceList.Create;

   ParseResult := TStringList.Create;
   ParseResult.Delimiter := ';';
   ParseResult.StrictDelimiter := True; // Otherwise it splits on spaces

   ProgressBar1.Position := 1;
   ProgressBar1.Update;
   ProgressBar1.Max := ResultList.Count + 1;

   for i:=0 to ResultList.Count-1 do
   begin
       ParseResult.DelimitedText := ResultList.Get(i);
       Net1 := ParseResult.Get(0);
       Net2 := ParseResult.Get(1);
       LayerName := ParseResult.Get(2);

       TrackList1 := UpdateTrackList(Net1, LayerName);
       TrackList2 := UpdateTrackList(Net2, LayerName);
       trkLen1 := GetTrackLength(TrackList1);
       trkLen2 := GetTrackLength(TrackList2);
       delta := Round(abs(trkLen2-trkLen1));

       if delta = 0 then
       begin
           ReportStr := ReportStr+LayerName+': ('+Net1+'/'+Net2+') MATCH'+NEWLINECODE;
       end
       else
       begin
           ReportStr := ReportStr+LayerName+':    Delta='+FloatToStr(delta)+NEWLINECODE;
           ReportStr := ReportStr+TABCODE+Net1+' = '+FloatToStr(trkLen1)+NEWLINECODE;
           ReportStr := ReportStr+TABCODE+Net2+' = '+FloatToStr(trkLen2)+NEWLINECODE;
           ReportStr := ReportStr+NEWLINECODE;
       end;

       ProgressBar1.Position := ProgressBar1.Position + 1;
       ProgressBar1.Update;
   end;
   MemoReport.Text := ReportStr;
end;

