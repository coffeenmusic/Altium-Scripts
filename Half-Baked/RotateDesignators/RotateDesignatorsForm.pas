{..............................................................................}
{ Summary   Rotate All Silkscreen / Assembly Designators                       }
{                                                                              }
{           This script provides a dialog-based interface to rotate every      }
{           designator on the PCB by a user-entered amount. Each designator    }
{           rotates around its own text origin, not as a group. For example,   }
{           entering 180 flips every designator to face the opposite           }
{           direction it was facing before.                                    }
{                                                                              }
{           Designators are found on any layer: the component Name text        }
{           (usually on Top/Bottom Overlay) and .Designator special strings    }
{           placed in footprints (usually on assembly mechanical layers).      }
{           The dialog lists every layer that contains designator text with    }
{           a count, so you can pick Top Overlay, Bottom Overlay, Top          }
{           Assembly, Bottom Assembly, or any combination.                     }
{                                                                              }
{ Features:                                                                    }
{           - Rotates each designator about its own anchor point              }
{           - Relative rotation: entered amount is added to current rotation  }
{           - Layer checklist built from designators actually on the board    }
{           - Optionally limit to selected components only                    }
{           - Sets designator autoposition to Manual so the rotation sticks   }
{           - Proper undo system integration (single undo step)               }
{                                                                              }
{ Usage:    Run the RunGUI procedure to launch the dialog                      }
{                                                                              }
{ Version:  1.2                                                                }
{ Created:  2026                                                               }
{..............................................................................}

Interface

Type
  TFormRotateDesignators = class(TForm)
    LabelRotation        : TLabel;
    LabelLayers          : TLabel;
    LabelStatus          : TLabel;
    Bevel1               : TBevel;
    EditRotation         : TEdit;
    CheckListBoxLayers   : TCheckListBox;
    CheckBoxSelectedOnly : TCheckBox;
    ButtonRotate         : TButton;
    ButtonClose          : TButton;
    procedure ButtonRotateClick(Sender: TObject);
    procedure ButtonCloseClick(Sender: TObject);
  End;

Var
    FormRotateDesignators : TFormRotateDesignators;
    Board                 : IPCB_Board;
    LayerIdList           : TList;   // TLayer ids, parallel to checklist items

Implementation

{..............................................................................}
{ Normalizes an angle in degrees to the range [0, 360)                         }
{..............................................................................}
Function NormalizeAngle(Angle : Double) : Double;
Begin
    Result := Angle;
    While Result >= 360 Do
        Result := Result - 360;
    While Result < 0 Do
        Result := Result + 360;
End;

{..............................................................................}
{ Returns True if the text object is a designator. The component Name text     }
{ reports IsDesignator = True; .Designator special strings placed in the       }
{ footprint (e.g. on assembly layers) are detected by their underlying         }
{ (unconverted) string, since Text may return the converted value              }
{..............................................................................}
Function IsDesignatorText(TextObj : IPCB_Text) : Boolean;
Begin
    Result := True;
    If TextObj.IsDesignator Then Exit;
    If UpperCase(TextObj.UnderlyingString) = '.DESIGNATOR' Then Exit;
    If UpperCase(TextObj.Text) = '.DESIGNATOR' Then Exit;
    Result := False;
End;

{..............................................................................}
{ Returns a display name for a layer, preferring the board's layer name        }
{..............................................................................}
Function LayerDisplayName(Layer : TLayer) : String;
Begin
    Result := Board.LayerName(Layer);
    If Result = '' Then
        Result := Layer2String(Layer);
End;

{..............................................................................}
{ Collects every designator text object on the board into TextList: each       }
{ component's Name text plus any .Designator special strings inside the        }
{ footprint. Uses a group iterator per component because board iterators do    }
{ not reliably return text primitives buried inside footprints                 }
{..............................................................................}
Procedure CollectDesignatorTexts(TextList : TInterfaceList; SelectedOnly : Boolean);
Var
    CompIter  : IPCB_BoardIterator;
    GroupIter : IPCB_GroupIterator;
    Comp      : IPCB_Component;
    TextObj   : IPCB_Text;
Begin
    CompIter := Board.BoardIterator_Create;
    CompIter.AddFilter_ObjectSet(MkSet(eComponentObject));
    CompIter.AddFilter_AllLayers;
    CompIter.AddFilter_Method(eProcessAll);

    Comp := CompIter.FirstPCBObject;
    While Comp <> Nil Do
    Begin
        If (Not SelectedOnly) Or Comp.Selected Then
        Begin
            // The component's Name text (the overlay designator)
            If Comp.Name <> Nil Then
                TextList.Add(Comp.Name);

            // Child text primitives, e.g. .Designator special strings on
            // assembly layers
            GroupIter := Comp.GroupIterator_Create;
            GroupIter.AddFilter_ObjectSet(MkSet(eTextObject));

            TextObj := GroupIter.FirstPCBObject;
            While TextObj <> Nil Do
            Begin
                If IsDesignatorText(TextObj) Then
                Begin
                    // Don't add the Name text twice if the group iterator
                    // happens to return it
                    If (Comp.Name = Nil) Or
                       (TextObj.I_ObjectAddress <> Comp.Name.I_ObjectAddress) Then
                        TextList.Add(TextObj);
                End;

                TextObj := GroupIter.NextPCBObject;
            End;

            Comp.GroupIterator_Destroy(GroupIter);
        End;

        Comp := CompIter.NextPCBObject;
    End;

    Board.BoardIterator_Destroy(CompIter);
End;

{..............................................................................}
{ Scans the board for designator text objects and fills the layer checklist    }
{ with each layer that contains at least one, including a count                }
{..............................................................................}
Procedure PopulateLayerList(Dummy : Integer);
Var
    TextList  : TInterfaceList;
    TextObj   : IPCB_Text;
    CountList : TList;
    LayerIdx  : Integer;
    I         : Integer;
Begin
    LayerIdList := TList.Create;
    CountList   := TList.Create;
    TextList    := TInterfaceList.Create;

    CollectDesignatorTexts(TextList, False);

    For I := 0 To TextList.Count - 1 Do
    Begin
        TextObj := TextList.Items[I];

        LayerIdx := LayerIdList.IndexOf(TextObj.Layer);
        If LayerIdx < 0 Then
        Begin
            LayerIdList.Add(TextObj.Layer);
            CountList.Add(1);
        End
        Else
            CountList.Items[LayerIdx] := CountList.Items[LayerIdx] + 1;
    End;

    TextList.Free;

    FormRotateDesignators.CheckListBoxLayers.Items.Clear;
    For I := 0 To LayerIdList.Count - 1 Do
    Begin
        FormRotateDesignators.CheckListBoxLayers.Items.Add(
            LayerDisplayName(LayerIdList.Items[I]) + '   (' +
            IntToStr(CountList.Items[I]) + ' designators)');
        FormRotateDesignators.CheckListBoxLayers.Checked[I] := True;
    End;

    CountList.Free;
End;

{..............................................................................}
{ Rotate button click handler - rotates designators on the checked layers      }
{..............................................................................}
Procedure TFormRotateDesignators.ButtonRotateClick(Sender: TObject);
Var
    TextObj       : IPCB_Text;
    Comp          : IPCB_Component;
    TextList      : TInterfaceList;
    CheckedLayers : TList;
    RotationDelta : Double;
    RotateCount   : Integer;
    I             : Integer;
Begin
    If Board = Nil Then Exit;

    // Parse and validate the rotation amount
    Try
        RotationDelta := StrToFloat(FormRotateDesignators.EditRotation.Text);
    Except
        ShowMessage('Please enter a valid rotation amount in degrees (e.g. 180 or -90).');
        Exit;
    End;

    // Build the list of checked layers
    CheckedLayers := TList.Create;
    For I := 0 To FormRotateDesignators.CheckListBoxLayers.Items.Count - 1 Do
        If FormRotateDesignators.CheckListBoxLayers.Checked[I] Then
            CheckedLayers.Add(LayerIdList.Items[I]);

    If CheckedLayers.Count = 0 Then
    Begin
        ShowMessage('Please check at least one layer to rotate designators on.');
        CheckedLayers.Free;
        Exit;
    End;

    RotateCount := 0;
    TextList    := TInterfaceList.Create;

    // Collect designator texts first, then modify
    CollectDesignatorTexts(TextList,
        FormRotateDesignators.CheckBoxSelectedOnly.Checked);

    // Now rotate the collected designators that are on checked layers
    Try
        PCBServer.PreProcess;

        For I := 0 To TextList.Count - 1 Do
        Begin
            TextObj := TextList.Items[I];

            If CheckedLayers.IndexOf(TextObj.Layer) < 0 Then Continue;

            PCBServer.SendMessageToRobots(TextObj.I_ObjectAddress, c_Broadcast, PCBM_BeginModify, c_NoEventData);

            // If this text is the component's Name (the overlay designator),
            // force autoposition to Manual so Altium does not snap it back
            Comp := TextObj.Component;
            If (Comp <> Nil) And (Comp.Name <> Nil) And
               (Comp.Name.I_ObjectAddress = TextObj.I_ObjectAddress) Then
            Begin
                PCBServer.SendMessageToRobots(Comp.I_ObjectAddress, c_Broadcast, PCBM_BeginModify, c_NoEventData);
                Comp.ChangeNameAutoposition(eAutoPos_Manual);
                PCBServer.SendMessageToRobots(Comp.I_ObjectAddress, c_Broadcast, PCBM_EndModify, c_NoEventData);
            End;

            // Rotate the designator around its own origin
            TextObj.Rotation := NormalizeAngle(TextObj.Rotation + RotationDelta);

            PCBServer.SendMessageToRobots(TextObj.I_ObjectAddress, c_Broadcast, PCBM_EndModify, c_NoEventData);

            Inc(RotateCount);
        End;
    Finally
        PCBServer.PostProcess;
        TextList.Free;
        CheckedLayers.Free;
    End;

    // Refresh the PCB view
    Board.ViewManager_FullUpdate;
    Client.SendMessage('PCB:Zoom', 'Action=Redraw', 255, Client.CurrentView);

    FormRotateDesignators.LabelStatus.Caption :=
        'Rotated ' + IntToStr(RotateCount) + ' designator(s).';
End;

{..............................................................................}
{ Close button click handler                                                   }
{..............................................................................}
Procedure TFormRotateDesignators.ButtonCloseClick(Sender: TObject);
Begin
    Close;
End;

{..............................................................................}
{ Main entry point - launches the Rotate Designators dialog                    }
{..............................................................................}
Procedure RunGUI;
Begin
    // Get current PCB board
    Board := PCBServer.GetCurrentPCBBoard;
    If Board = Nil Then
    Begin
        ShowMessage('Please open a PCB document first.');
        Exit;
    End;

    // Fill the layer checklist from designators found on the board
    PopulateLayerList(0);

    FormRotateDesignators.ShowModal;

    // Clean up
    If LayerIdList <> Nil Then
        LayerIdList.Free;
End;

{..............................................................................}
