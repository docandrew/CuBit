------------------------------------------------------------------------------
--  CuBit Desktop
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body Desktop_Icon_Grid with SPARK_Mode is

   function Make_Key (S : String) return Bounded_Key is
      R : Bounded_Key;
      N : constant Natural := Natural'Min (S'Length, Max_Key_Len);
   begin
      if N > 0 then
         for I in 0 .. N - 1 loop
            R.Data (1 + I) := S (S'First + I);
         end loop;
      end if;
      R.Len := N;
      return R;
   end Make_Key;

   function Make_Label (S : String) return Bounded_Label is
      R : Bounded_Label;
      N : constant Natural := Natural'Min (S'Length, Max_Label_Len);
   begin
      if N > 0 then
         for I in 0 .. N - 1 loop
            R.Data (1 + I) := S (S'First + I);
         end loop;
      end if;
      R.Len := N;
      return R;
   end Make_Label;

   function Make_Target (S : String) return Bounded_Target is
      R : Bounded_Target;
      N : constant Natural := Natural'Min (S'Length, Max_Target_Len);
   begin
      if N > 0 then
         for I in 0 .. N - 1 loop
            R.Data (1 + I) := S (S'First + I);
         end loop;
      end if;
      R.Len := N;
      return R;
   end Make_Target;

   function Lower_Char (Ch : Character) return Character is
     (if Ch in 'A' .. 'Z'
      then Character'Val (Character'Pos (Ch) - Character'Pos ('A') + Character'Pos ('a'))
      else Ch);

   function Name_Less (A, B : Bounded_Label) return Boolean is
      Lim : constant Natural := Natural'Min (A.Len, B.Len);
   begin
      for I in 1 .. Lim loop
         declare
            CA : constant Character := Lower_Char (A.Data (I));
            CB : constant Character := Lower_Char (B.Data (I));
         begin
            if CA /= CB then
               return CA < CB;
            end if;
         end;
      end loop;
      return A.Len < B.Len;
   end Name_Less;

   function Extension_Of (L : Bounded_Label) return Bounded_Label is
      Dot : Natural := 0;
   begin
      for I in reverse 1 .. L.Len loop
         if L.Data (I) = '.' then
            Dot := I;
            exit;
         end if;
      end loop;
      if Dot > 1 and then Dot < L.Len then
         return Make_Label (L.Data (Dot + 1 .. L.Len));
      end if;
      return Make_Label ("");
   end Extension_Of;

   function Item_Less (A, B : Desktop_Item; Mode : Sort_Mode) return Boolean is
   begin
      case Mode is
         when Sort_Manual | Sort_By_Name =>
            return Name_Less (A.Label, B.Label);
         when Sort_By_Kind =>
            if A.Kind /= B.Kind then
               return A.Kind < B.Kind;
            end if;
            return Name_Less (A.Label, B.Label);
         when Sort_By_Type =>
            if A.Kind /= B.Kind then
               return A.Kind < B.Kind;
            end if;
            declare
               EA : constant Bounded_Label := Extension_Of (A.Label);
               EB : constant Bounded_Label := Extension_Of (B.Label);
            begin
               if EA.Len /= EB.Len or else EA.Data (1 .. EA.Len) /= EB.Data (1 .. EB.Len) then
                  return Name_Less (EA, EB);
               end if;
            end;
            return Name_Less (A.Label, B.Label);
      end case;
   end Item_Less;

   function Compute_Metrics (Work_Area : G.Box; Preset : Icon_Size_Preset) return Grid_Metrics is
      Edge  : constant Positive := Icon_Edge_Of (Preset);
      CW    : constant Positive := (case Preset is when Size_32 => 78, when Size_48 => 94, when Size_64 => 110);
      CH    : constant Positive := (case Preset is when Size_32 => 80, when Size_48 => 98, when Size_64 => 116);
      Gap_X : constant Natural := 8;
      Gap_Y : constant Natural := 8;
      Pad   : constant Natural := 14;
      Usable_W : constant Natural := G.Saturating_Sub (Work_Area.W, Pad * 2);
      Usable_H : constant Natural := G.Saturating_Sub (Work_Area.H, Pad * 2);
      Raw_C : constant Natural := (Usable_W + Gap_X) / (CW + Gap_X);
      Raw_R : constant Natural := (Usable_H + Gap_Y) / (CH + Gap_Y);
      Cols  : constant Positive := Natural'Max (1, Natural'Min (Positive (Grid_Col'Last) + 1, Raw_C));
      Rows  : constant Positive := Natural'Max (1, Natural'Min (Positive (Grid_Row'Last) + 1, Raw_R));
   begin
      return
        (Origin_X  => G.Saturating_Add (Work_Area.X, Pad),
         Origin_Y  => G.Saturating_Add (Work_Area.Y, Pad),
         Cell_W    => CW,
         Cell_H    => CH,
         Gap_X     => Gap_X,
         Gap_Y     => Gap_Y,
         Icon_Edge => Edge,
         Cols      => Cols,
         Rows      => Rows);
   end Compute_Metrics;

   function Cell_Box (M : Grid_Metrics; Col : Grid_Col; Row : Grid_Row) return G.Box is
      Step_X : constant Natural := M.Cell_W + M.Gap_X;
      Step_Y : constant Natural := M.Cell_H + M.Gap_Y;
   begin
      return
        (X => G.Saturating_Add (M.Origin_X, Natural (Col) * Step_X),
         Y => G.Saturating_Add (M.Origin_Y, Natural (Row) * Step_Y),
         W => M.Cell_W,
         H => M.Cell_H);
   end Cell_Box;

   function Icon_Box (M : Grid_Metrics; Col : Grid_Col; Row : Grid_Row) return G.Box is
      C : constant G.Box := Cell_Box (M, Col, Row);
      Off_X : constant Natural := G.Saturating_Sub (C.W, M.Icon_Edge) / 2;
   begin
      return
        (X => G.Saturating_Add (C.X, Off_X),
         Y => G.Saturating_Add (C.Y, 6),
         W => M.Icon_Edge,
         H => M.Icon_Edge);
   end Icon_Box;

   function Label_Box (M : Grid_Metrics; Col : Grid_Col; Row : Grid_Row) return G.Box is
      C : constant G.Box := Cell_Box (M, Col, Row);
      Top : constant Natural := 6 + M.Icon_Edge + 4;
   begin
      return
        (X => G.Saturating_Add (C.X, 2),
         Y => G.Saturating_Add (C.Y, Top),
         W => G.Saturating_Sub (C.W, 4),
         H => G.Saturating_Sub (C.H, Top + 2));
   end Label_Box;

   procedure Pixel_To_Cell
     (M   : Grid_Metrics;
      X   : Natural;
      Y   : Natural;
      Col : out Grid_Col;
      Row : out Grid_Row)
   is
      Step_X : constant Positive := M.Cell_W + M.Gap_X;
      Step_Y : constant Positive := M.Cell_H + M.Gap_Y;
      Rel_X  : constant Natural := G.Saturating_Sub (X, M.Origin_X);
      Rel_Y  : constant Natural := G.Saturating_Sub (Y, M.Origin_Y);
      Raw_C  : constant Natural := Rel_X / Step_X;
      Raw_R  : constant Natural := Rel_Y / Step_Y;
   begin
      Col := Grid_Col (Natural'Min (M.Cols - 1, Raw_C));
      Row := Grid_Row (Natural'Min (M.Rows - 1, Raw_R));
   end Pixel_To_Cell;

   function Find_By_Key (S : Grid_State; Key : Bounded_Key) return Item_Count is
   begin
      for I in 1 .. S.Count loop
         if Same_Key (S.Items (I).Key, Key) then
            return I;
         end if;
      end loop;
      return 0;
   end Find_By_Key;

   function Find_Saved (S : Grid_State; Key : Bounded_Key) return Item_Count is
   begin
      for I in 1 .. S.Saved_Count loop
         if Same_Key (S.Saved (I).Key, Key) then
            return I;
         end if;
      end loop;
      return 0;
   end Find_Saved;

   function Cell_Occupied
     (S      : Grid_State;
      Col    : Grid_Col;
      Row    : Grid_Row;
      Ignore : Item_Count := 0) return Boolean
   is
   begin
      for I in 1 .. S.Count loop
         if I /= Ignore and then S.Items (I).Has_Position
           and then S.Items (I).Col = Col and then S.Items (I).Row = Row
         then
            return True;
         end if;
      end loop;
      return False;
   end Cell_Occupied;

   procedure Find_Nearest_Free
     (S        : Grid_State;
      Want_Col : Grid_Col;
      Want_Row : Grid_Row;
      Ignore   : Item_Count;
      Out_Col  : out Grid_Col;
      Out_Row  : out Grid_Row;
      Found    : out Boolean)
   is
      Max_C     : constant Grid_Col := Grid_Col (S.Metrics.Cols - 1);
      Max_R     : constant Grid_Row := Grid_Row (S.Metrics.Rows - 1);
      Clamp_C   : constant Grid_Col := Grid_Col'Min (Want_Col, Max_C);
      Clamp_R   : constant Grid_Row := Grid_Row'Min (Want_Row, Max_R);
      Best_Dist : Natural := Natural'Last;
   begin
      Out_Col := Clamp_C;
      Out_Row := Clamp_R;
      Found   := False;
      for C in 0 .. Max_C loop
         for R in 0 .. Max_R loop
            if not Cell_Occupied (S, C, R, Ignore) then
               declare
                  DC : constant Natural :=
                    (if C >= Clamp_C then Natural (C) - Natural (Clamp_C)
                     else Natural (Clamp_C) - Natural (C));
                  DR : constant Natural :=
                    (if R >= Clamp_R then Natural (R) - Natural (Clamp_R)
                     else Natural (Clamp_R) - Natural (R));
                  Dist : constant Natural := DC + DR;
               begin
                  if not Found or else Dist < Best_Dist then
                     Best_Dist := Dist;
                     Out_Col := C;
                     Out_Row := R;
                     Found := True;
                  end if;
               end;
            end if;
         end loop;
      end loop;
   end Find_Nearest_Free;

   procedure Set_Saved_Pos
     (S   : in out Grid_State;
      Key : Bounded_Key;
      Col : Grid_Col;
      Row : Grid_Row)
   is
      Idx : constant Item_Count := Find_Saved (S, Key);
   begin
      if Key.Len = 0 then
         return;
      end if;
      if Idx /= 0 then
         S.Saved (Idx).Col := Col;
         S.Saved (Idx).Row := Row;
      elsif S.Saved_Count < Max_Desktop_Items then
         S.Saved_Count := S.Saved_Count + 1;
         S.Saved (S.Saved_Count) := (Key => Key, Col => Col, Row => Row);
      end if;
   end Set_Saved_Pos;

   procedure Find_First_Free_Column_Major
     (S       : Grid_State;
      Ignore  : Item_Count;
      Out_Col : out Grid_Col;
      Out_Row : out Grid_Row;
      Found   : out Boolean)
   is
      Max_C : constant Grid_Col := Grid_Col (S.Metrics.Cols - 1);
      Max_R : constant Grid_Row := Grid_Row (S.Metrics.Rows - 1);
   begin
      Out_Col := 0;
      Out_Row := 0;
      Found   := False;
      for C in 0 .. Max_C loop
         for R in 0 .. Max_R loop
            if not Cell_Occupied (S, C, R, Ignore) then
               Out_Col := C;
               Out_Row := R;
               Found   := True;
               return;
            end if;
         end loop;
      end loop;
   end Find_First_Free_Column_Major;

   procedure Clamp_And_Resolve_All (S : in out Grid_State) is
      Max_C : constant Grid_Col := Grid_Col (S.Metrics.Cols - 1);
      Max_R : constant Grid_Row := Grid_Row (S.Metrics.Rows - 1);
      NC    : Grid_Col;
      NR    : Grid_Row;
      Ok    : Boolean;
   begin
      for I in 1 .. S.Count loop
         if S.Items (I).Has_Position then
            declare
               Want_C : constant Grid_Col := Grid_Col'Min (S.Items (I).Col, Max_C);
               Want_R : constant Grid_Row := Grid_Row'Min (S.Items (I).Row, Max_R);
            begin
               S.Items (I).Has_Position := False;
               Find_Nearest_Free (S, Want_C, Want_R, I, NC, NR, Ok);
               if Ok then
                  S.Items (I).Col := NC;
                  S.Items (I).Row := NR;
               else
                  S.Items (I).Col := Want_C;
                  S.Items (I).Row := Want_R;
               end if;
               S.Items (I).Has_Position := True;
            end;
         end if;
      end loop;
      --  Auto-flow column-major for any remaining unplaced items.
      for I in 1 .. S.Count loop
         if not S.Items (I).Has_Position then
            Find_First_Free_Column_Major (S, I, NC, NR, Ok);
            if Ok then
               S.Items (I).Col := NC;
               S.Items (I).Row := NR;
            else
               S.Items (I).Col := 0;
               S.Items (I).Row := 0;
            end if;
            S.Items (I).Has_Position := True;
         end if;
      end loop;
   end Clamp_And_Resolve_All;

   procedure Configure_Work_Area
     (S         : in out Grid_State;
      Work_Area : G.Box;
      Preset    : Icon_Size_Preset)
   is
   begin
      S.Work_Area := Work_Area;
      S.Preset := Preset;
      S.Metrics := Compute_Metrics (Work_Area, Preset);
      if S.Sort = Sort_Manual then
         --  Re-apply saved coordinates where they now fit, then clamp/resolve.
         for I in 1 .. S.Count loop
            declare
               SI : constant Item_Count := Find_Saved (S, S.Items (I).Key);
            begin
               if SI /= 0 then
                  S.Items (I).Col := S.Saved (SI).Col;
                  S.Items (I).Row := S.Saved (SI).Row;
                  S.Items (I).Has_Position := True;
               end if;
            end;
         end loop;
         Clamp_And_Resolve_All (S);
      else
         Clean_Up_Grid (S, S.Sort);
      end if;
   end Configure_Work_Area;

   procedure Begin_Rebuild (S : in out Grid_State) is
   begin
      --  Remember currently placed positions before clearing item list.
      for I in 1 .. S.Count loop
         if S.Items (I).Has_Position and then S.Sort = Sort_Manual then
            declare
               Item_Key : constant Bounded_Key := S.Items (I).Key;
            begin
               Set_Saved_Pos (S, Item_Key, S.Items (I).Col, S.Items (I).Row);
            end;
         end if;
      end loop;
      S.Count := 0;
      S.Hover_Index := 0;
      S.Focus_Index := 0;
      S.Anchor_Index := 0;
   end Begin_Rebuild;

   procedure Append_Item (S : in out Grid_State; Item : Desktop_Item) is
   begin
      if S.Count < Max_Desktop_Items and then Find_By_Key (S, Item.Key) = 0 then
         S.Count := S.Count + 1;
         S.Items (S.Count) := Item;
         S.Items (S.Count).Has_Position := False;
      end if;
   end Append_Item;

   procedure Finish_Rebuild (S : in out Grid_State) is
   begin
      if S.Sort = Sort_Manual then
         for I in 1 .. S.Count loop
            declare
               SI : constant Item_Count := Find_Saved (S, S.Items (I).Key);
            begin
               if SI /= 0 then
                  S.Items (I).Col := S.Saved (SI).Col;
                  S.Items (I).Row := S.Saved (SI).Row;
                  S.Items (I).Has_Position := True;
               end if;
            end;
         end loop;
         Clamp_And_Resolve_All (S);
      else
         Clean_Up_Grid (S, S.Sort);
      end if;
   end Finish_Rebuild;

   procedure Clean_Up_Grid (S : in out Grid_State; Mode : Sort_Mode) is
      Tmp : Desktop_Item;
      Col : Natural := 0;
      Row : Natural := 0;
   begin
      S.Sort := Mode;
      if Mode /= Sort_Manual and then S.Count > 1 then
         --  Insertion sort (stable, bounded, zero stack).
         for I in 2 .. S.Count loop
            Tmp := S.Items (I);
            declare
               J : Natural := I - 1;
            begin
               while J >= 1 and then Item_Less (Tmp, S.Items (J), Mode) loop
                  pragma Loop_Invariant (J <= I - 1);
                  S.Items (J + 1) := S.Items (J);
                  J := J - 1;
               end loop;
               S.Items (J + 1) := Tmp;
            end;
         end loop;
      end if;
      for I in 1 .. S.Count loop
         pragma Loop_Invariant (Col <= I - 1 and then Row < S.Metrics.Rows);
         S.Items (I).Col := Grid_Col (Natural'Min (S.Metrics.Cols - 1, Col));
         S.Items (I).Row := Grid_Row (Natural'Min (S.Metrics.Rows - 1, Row));
         S.Items (I).Has_Position := True;
         declare
            Item_Key : constant Bounded_Key := S.Items (I).Key;
         begin
            Set_Saved_Pos (S, Item_Key, S.Items (I).Col, S.Items (I).Row);
         end;
         Row := Row + 1;
         if Row >= S.Metrics.Rows then
            Row := 0;
            Col := Col + 1;
         end if;
      end loop;
   end Clean_Up_Grid;

   function Point_In (X, Y : Natural; B : G.Box) return Boolean is
     (not G.Is_Empty (B)
      and then X >= B.X and then X < G.Right_Edge (B)
      and then Y >= B.Y and then Y < G.Bottom_Edge (B));

   function Hit_Item (S : Grid_State; X, Y : Natural) return Item_Count is
   begin
      if not S.Visible then
         return 0;
      end if;
      for I in reverse 1 .. S.Count loop
         if Point_In (X, Y, Icon_Box (S.Metrics, S.Items (I).Col, S.Items (I).Row))
           or else Point_In (X, Y, Label_Box (S.Metrics, S.Items (I).Col, S.Items (I).Row))
         then
            return I;
         end if;
      end loop;
      return 0;
   end Hit_Item;

   function Selected_Count (S : Grid_State) return Item_Count is
      C : Item_Count := 0;
   begin
      for I in 1 .. S.Count loop
         pragma Loop_Invariant (C <= I - 1);
         if S.Items (I).Selected then
            C := C + 1;
         end if;
      end loop;
      return C;
   end Selected_Count;

   function First_Selected (S : Grid_State) return Item_Count is
   begin
      for I in 1 .. S.Count loop
         if S.Items (I).Selected then
            return I;
         end if;
      end loop;
      return 0;
   end First_Selected;

   procedure Clear_Selection (S : in out Grid_State) is
   begin
      for I in 1 .. S.Count loop
         S.Items (I).Selected := False;
      end loop;
      S.Focus_Index := 0;
   end Clear_Selection;

   procedure Select_All (S : in out Grid_State) is
   begin
      for I in 1 .. S.Count loop
         S.Items (I).Selected := True;
      end loop;
      if S.Count > 0 and then S.Focus_Index = 0 then
         S.Focus_Index := 1;
      end if;
   end Select_All;

   function Marquee_Box (S : Grid_State) return G.Box is
      X0, Y0, X1, Y1 : Natural;
   begin
      if S.Drag /= Drag_Marquee or else not S.Drag_Moved then
         return G.Empty_Box;
      end if;
      X0 := Natural'Min (S.Drag_Start_X, S.Drag_Cur_X);
      Y0 := Natural'Min (S.Drag_Start_Y, S.Drag_Cur_Y);
      X1 := Natural'Max (S.Drag_Start_X, S.Drag_Cur_X);
      Y1 := Natural'Max (S.Drag_Start_Y, S.Drag_Cur_Y);
      return (X => X0, Y => Y0, W => G.Saturating_Sub (X1, X0), H => G.Saturating_Sub (Y1, Y0));
   end Marquee_Box;

   procedure Handle_Pointer_Down
     (S       : in out Grid_State;
      X, Y    : Natural;
      Now_Ms  : Unsigned_64;
      Ctrl    : Boolean;
      Shift   : Boolean;
      Outcome : out Pointer_Outcome)
   is
      Hit : constant Item_Count := Hit_Item (S, X, Y);
   begin
      Outcome := (others => <>);
      if not S.Visible then
         return;
      end if;

      S.Drag_Start_X := X;
      S.Drag_Start_Y := Y;
      S.Drag_Cur_X := X;
      S.Drag_Cur_Y := Y;
      S.Drag_Moved := False;

      if Hit /= 0 then
         declare
            DX : constant Natural :=
              (if X >= S.Last_Click_X then X - S.Last_Click_X else S.Last_Click_X - X);
            DY : constant Natural :=
              (if Y >= S.Last_Click_Y then Y - S.Last_Click_Y else S.Last_Click_Y - Y);
            Is_Double : constant Boolean :=
              not Ctrl and then not Shift
              and then Hit = S.Last_Click_Idx
              and then Now_Ms >= S.Last_Click_Ms
              and then Now_Ms - S.Last_Click_Ms <= Double_Click_Ms
              and then DX <= 6 and then DY <= 6;
         begin
            if Is_Double then
               S.Last_Click_Idx := 0;
               S.Drag := Drag_None;
               Outcome.Double_Clicked := Hit;
               return;
            end if;
            S.Last_Click_Idx := Hit;
            S.Last_Click_Ms := Now_Ms;
            S.Last_Click_X := X;
            S.Last_Click_Y := Y;
         end;

         if Ctrl then
            S.Items (Hit).Selected := not S.Items (Hit).Selected;
            S.Focus_Index := (if S.Items (Hit).Selected then Hit else First_Selected (S));
            S.Anchor_Index := Hit;
         elsif Shift and then S.Anchor_Index in 1 .. S.Count then
            declare
               Lo : constant Item_Index := Item_Index'Min (S.Anchor_Index, Hit);
               Hi : constant Item_Index := Item_Index'Max (S.Anchor_Index, Hit);
            begin
               Clear_Selection (S);
               for I in Lo .. Hi loop
                  S.Items (I).Selected := True;
               end loop;
               S.Focus_Index := Hit;
            end;
         else
            if not S.Items (Hit).Selected then
               Clear_Selection (S);
               S.Items (Hit).Selected := True;
            end if;
            S.Focus_Index := Hit;
            S.Anchor_Index := Hit;
         end if;

         S.Drag := Drag_Icons;
         S.Drag_Lead := Hit;
         Outcome.Changed := True;
      else
         S.Last_Click_Idx := 0;
         if not Ctrl then
            if Selected_Count (S) > 0 or else S.Focus_Index /= 0 then
               Clear_Selection (S);
               S.Anchor_Index := 0;
               Outcome.Changed := True;
            end if;
         end if;
         S.Drag := Drag_Marquee;
         S.Drag_Lead := 0;
      end if;
   end Handle_Pointer_Down;

   procedure Handle_Pointer_Move
     (S       : in out Grid_State;
      X, Y    : Natural;
      Changed : out Boolean)
   is
      New_Hover : Item_Count;
   begin
      Changed := False;
      if not S.Visible then
         return;
      end if;

      if S.Drag /= Drag_None then
         S.Drag_Cur_X := X;
         S.Drag_Cur_Y := Y;
         declare
            DX : constant Natural :=
              (if X >= S.Drag_Start_X then X - S.Drag_Start_X else S.Drag_Start_X - X);
            DY : constant Natural :=
              (if Y >= S.Drag_Start_Y then Y - S.Drag_Start_Y else S.Drag_Start_Y - Y);
         begin
            if not S.Drag_Moved and then (DX >= Drag_Threshold_Px or else DY >= Drag_Threshold_Px) then
               S.Drag_Moved := True;
            end if;
         end;
         if S.Drag_Moved then
            if S.Drag = Drag_Marquee then
               declare
                  MB : constant G.Box := Marquee_Box (S);
               begin
                  for I in 1 .. S.Count loop
                     declare
                        CB : constant G.Box := Cell_Box (S.Metrics, S.Items (I).Col, S.Items (I).Row);
                        Hit : constant Boolean := not G.Is_Empty (G.Intersect (MB, CB));
                     begin
                        if S.Items (I).Selected /= Hit then
                           S.Items (I).Selected := Hit;
                        end if;
                     end;
                  end loop;
               end;
            end if;
            Changed := True;
         end if;
         return;
      end if;

      New_Hover := Hit_Item (S, X, Y);
      if New_Hover /= S.Hover_Index then
         S.Hover_Index := New_Hover;
         Changed := True;
      end if;
   end Handle_Pointer_Move;

   function Find_At_Cell
     (S      : Grid_State;
      Col    : Grid_Col;
      Row    : Grid_Row;
      Ignore : Item_Count := 0) return Item_Count
   is
   begin
      for I in 1 .. S.Count loop
         if I /= Ignore and then S.Items (I).Has_Position
           and then S.Items (I).Col = Col and then S.Items (I).Row = Row
         then
            return I;
         end if;
      end loop;
      return 0;
   end Find_At_Cell;

   procedure Save_All_Positions (S : in out Grid_State) is
   begin
      for I in 1 .. S.Count loop
         if S.Items (I).Has_Position then
            declare
               Item_Key : constant Bounded_Key := S.Items (I).Key;
            begin
               Set_Saved_Pos (S, Item_Key, S.Items (I).Col, S.Items (I).Row);
            end;
         end if;
      end loop;
   end Save_All_Positions;

   procedure Handle_Pointer_Up
     (S       : in out Grid_State;
      X, Y    : Natural;
      Outcome : out Pointer_Outcome)
   is
      Lead_Col, Dest_Col : Grid_Col;
      Lead_Row, Dest_Row : Grid_Row;
      D_Col, D_Row       : Integer;
   begin
      Outcome := (others => <>);
      if S.Drag /= Drag_None and then not S.Drag_Moved then
         declare
            DX : constant Natural :=
              (if X >= S.Drag_Start_X then X - S.Drag_Start_X else S.Drag_Start_X - X);
            DY : constant Natural :=
              (if Y >= S.Drag_Start_Y then Y - S.Drag_Start_Y else S.Drag_Start_Y - Y);
         begin
            if DX >= Drag_Threshold_Px or else DY >= Drag_Threshold_Px then
               S.Drag_Moved := True;
            end if;
         end;
      end if;
      if S.Drag = Drag_Icons and then S.Drag_Moved and then S.Drag_Lead in 1 .. S.Count then
         Lead_Col := S.Items (S.Drag_Lead).Col;
         Lead_Row := S.Items (S.Drag_Lead).Row;
         Pixel_To_Cell (S.Metrics, X, Y, Dest_Col, Dest_Row);
         D_Col := Integer (Dest_Col) - Integer (Lead_Col);
         D_Row := Integer (Dest_Row) - Integer (Lead_Row);

         if D_Col /= 0 or else D_Row /= 0 then
            --  Switching to manual grid upon explicit drag-and-drop.
            S.Sort := Sort_Manual;

            if Selected_Count (S) = 1 and then S.Items (S.Drag_Lead).Selected then
               --  Single-item drop: land directly on (Dest_Col, Dest_Row);
               --  if another icon occupies that cell, swap their cells cleanly.
               declare
                  Occ : constant Item_Count :=
                    Find_At_Cell (S, Dest_Col, Dest_Row, Ignore => S.Drag_Lead);
               begin
                  S.Items (S.Drag_Lead).Col := Dest_Col;
                  S.Items (S.Drag_Lead).Row := Dest_Row;
                  S.Items (S.Drag_Lead).Has_Position := True;
                  if Occ in 1 .. S.Count then
                     S.Items (Occ).Col := Lead_Col;
                     S.Items (Occ).Row := Lead_Row;
                     S.Items (Occ).Has_Position := True;
                  end if;
               end;
            else
               --  Multi-item group move: lift selected items, place them at
               --  their requested cells (nudging any displaced non-selected
               --  occupant cleanly so the user's drop lands where intended).
               declare
                  Max_C : constant Integer := S.Metrics.Cols - 1;
                  Max_R : constant Integer := S.Metrics.Rows - 1;
                  type Target_Cell is record
                     Want_C : Grid_Col := 0;
                     Want_R : Grid_Row := 0;
                     Moving : Boolean := False;
                  end record;
                  Targets : array (Item_Index) of Target_Cell := [others => <>];
                  Displaced : array (Item_Index) of Boolean := [others => False];
                  NC      : Grid_Col;
                  NR      : Grid_Row;
                  Ok      : Boolean;
               begin
                  for I in 1 .. S.Count loop
                     if S.Items (I).Selected then
                        declare
                           TC : constant Integer :=
                             Integer'Max (0, Integer'Min (Max_C, Integer (S.Items (I).Col) + D_Col));
                           TR : constant Integer :=
                             Integer'Max (0, Integer'Min (Max_R, Integer (S.Items (I).Row) + D_Row));
                        begin
                           Targets (I) := (Grid_Col (TC), Grid_Row (TR), True);
                           S.Items (I).Has_Position := False;
                        end;
                     end if;
                  end loop;

                  for I in 1 .. S.Count loop
                     if Targets (I).Moving then
                        declare
                           Occ : constant Item_Count :=
                             Find_At_Cell (S, Targets (I).Want_C, Targets (I).Want_R, Ignore => I);
                        begin
                           if Occ in 1 .. S.Count and then not Targets (Occ).Moving then
                              Displaced (Occ) := True;
                              S.Items (Occ).Has_Position := False;
                           end if;
                        end;
                        Find_Nearest_Free (S, Targets (I).Want_C, Targets (I).Want_R, I, NC, NR, Ok);
                        if Ok then
                           S.Items (I).Col := NC;
                           S.Items (I).Row := NR;
                        else
                           S.Items (I).Col := Targets (I).Want_C;
                           S.Items (I).Row := Targets (I).Want_R;
                        end if;
                        S.Items (I).Has_Position := True;
                     end if;
                  end loop;

                  for I in 1 .. S.Count loop
                     if Displaced (I) then
                        Find_Nearest_Free (S, S.Items (I).Col, S.Items (I).Row, I, NC, NR, Ok);
                        if Ok then
                           S.Items (I).Col := NC;
                           S.Items (I).Row := NR;
                        end if;
                        S.Items (I).Has_Position := True;
                     end if;
                  end loop;
               end;
            end if;

            --  Persist EVERY placed item's coordinate so stationary icons
            --  never drift or re-flow on future folder/volume updates.
            Save_All_Positions (S);
            Outcome.Layout_Persisted := True;
         end if;
         Outcome.Changed := True;
      elsif S.Drag = Drag_Marquee and then S.Drag_Moved then
         Outcome.Changed := True;
      end if;

      S.Drag := Drag_None;
      S.Drag_Moved := False;
      S.Drag_Lead := 0;
      S.Hover_Index := Hit_Item (S, X, Y);
   end Handle_Pointer_Up;

   procedure Cancel_Drag (S : in out Grid_State; Changed : out Boolean) is
   begin
      Changed := S.Drag /= Drag_None and then S.Drag_Moved;
      S.Drag := Drag_None;
      S.Drag_Moved := False;
      S.Drag_Lead := 0;
   end Cancel_Drag;

   procedure Handle_Secondary_Press
     (S       : in out Grid_State;
      X, Y    : Natural;
      Hit_Idx : out Item_Count;
      Changed : out Boolean)
   is
   begin
      Changed := False;
      Hit_Idx := Hit_Item (S, X, Y);
      if Hit_Idx /= 0 then
         if not S.Items (Hit_Idx).Selected then
            Clear_Selection (S);
            S.Items (Hit_Idx).Selected := True;
            S.Focus_Index := Hit_Idx;
            S.Anchor_Index := Hit_Idx;
            Changed := True;
         end if;
      else
         if Selected_Count (S) > 0 then
            Clear_Selection (S);
            Changed := True;
         end if;
      end if;
   end Handle_Secondary_Press;

   procedure Move_Focus
     (S       : in out Grid_State;
      Dir     : Nav_Direction;
      Extend  : Boolean;
      Changed : out Boolean)
   is
      Best      : Item_Count := 0;
      Best_Dist : Natural := Natural'Last;
   begin
      Changed := False;
      if not S.Visible or else S.Count = 0 then
         return;
      end if;
      if S.Focus_Index not in 1 .. S.Count then
         S.Focus_Index := 1;
         S.Anchor_Index := 1;
         Clear_Selection (S);
         S.Items (1).Selected := True;
         Changed := True;
         return;
      end if;

      declare
         FC : constant Integer := Integer (S.Items (S.Focus_Index).Col);
         FR : constant Integer := Integer (S.Items (S.Focus_Index).Row);
      begin
         for I in 1 .. S.Count loop
            if I /= S.Focus_Index then
               declare
                  DC   : constant Integer := Integer (S.Items (I).Col) - FC;
                  DR   : constant Integer := Integer (S.Items (I).Row) - FR;
                  OK   : constant Boolean :=
                    (case Dir is
                        when Nav_Up    => DR < 0,
                        when Nav_Down  => DR > 0,
                        when Nav_Left  => DC < 0,
                        when Nav_Right => DC > 0);
                  Main : constant Natural :=
                    (case Dir is
                        when Nav_Up | Nav_Down    => Natural (abs DR),
                        when Nav_Left | Nav_Right => Natural (abs DC));
                  Side : constant Natural :=
                    (case Dir is
                        when Nav_Up | Nav_Down    => Natural (abs DC),
                        when Nav_Left | Nav_Right => Natural (abs DR));
                  Score : constant Natural := Main + Side * 4;
               begin
                  if OK and then Score < Best_Dist then
                     Best_Dist := Score;
                     Best := I;
                  end if;
               end;
            end if;
         end loop;
      end;

      if Best /= 0 then
         S.Focus_Index := Best;
         if not Extend then
            Clear_Selection (S);
            S.Anchor_Index := Best;
         end if;
         S.Items (Best).Selected := True;
         Changed := True;
      end if;
   end Move_Focus;

end Desktop_Icon_Grid;
