------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body Zones_Model with
   SPARK_Mode => On
is
   procedure Build_Hierarchy_Order
     (Zones     : Zone_Array;
      Count     : Zone_Count;
      Order     : out Order_Array;
      Depths    : out Depth_Array;
      Out_Count : out Zone_Count)
   is
      Visited     : array (Zone_Index) of Boolean := [others => False];
      Stack_Idx   : array (Zone_Index) of Zone_Index := [others => 1];
      Stack_Depth : array (Zone_Index) of Natural := [others => 0];
      Top         : Zone_Count := 0;

      function Has_Parent_In_List (I : Zone_Index) return Boolean is
      begin
         if Zones (I).Parent_Word = 0 then
            return False;
         end if;
         for J in 1 .. Count loop
            if J /= I and then Zones (J).Domain_Word = Zones (I).Parent_Word then
               return True;
            end if;
         end loop;
         return False;
      end Has_Parent_In_List;

      procedure Push_Node (Idx : Zone_Index; D : Natural) is
      begin
         if not Visited (Idx) and then Top < Count and then Top < Max_Zones then
            Visited (Idx) := True;
            Top := Top + 1;
            Stack_Idx (Top) := Idx;
            Stack_Depth (Top) := D;
         end if;
      end Push_Node;
   begin
      Order := [others => 1];
      Depths := [others => 0];
      Out_Count := 0;

      if Count = 0 then
         return;
      end if;

      --  Push roots in reverse order so the first root pops first.
      for Rev in reverse 1 .. Count loop
         pragma Loop_Invariant (Top <= Count);
         pragma Loop_Invariant (for all S in 1 .. Top => Stack_Idx (S) <= Count);
         if not Has_Parent_In_List (Rev) then
            Push_Node (Rev, 0);
         end if;
      end loop;

      --  Iterative DFS bounded by Max_Zones pops.
      for Step in 1 .. Max_Zones loop
         pragma Loop_Invariant (Out_Count <= Count);
         pragma Loop_Invariant (Top <= Count);
         pragma Loop_Invariant (for all K in 1 .. Out_Count => Order (K) <= Count);
         pragma Loop_Invariant (for all S in 1 .. Top => Stack_Idx (S) <= Count);
         exit when Top = 0 or else Out_Count >= Count;

         declare
            Cur   : constant Zone_Index := Stack_Idx (Top);
            Cur_D : constant Natural := Stack_Depth (Top);
         begin
            Top := Top - 1;
            Out_Count := Out_Count + 1;
            Order (Out_Count) := Cur;
            Depths (Out_Count) := Cur_D;

            --  Push direct children of Cur in reverse order.
            for Rev in reverse 1 .. Count loop
               pragma Loop_Invariant (Top <= Count);
               pragma Loop_Invariant (for all S in 1 .. Top => Stack_Idx (S) <= Count);
               if not Visited (Rev)
                 and then Zones (Rev).Parent_Word /= 0
                 and then Zones (Rev).Parent_Word = Zones (Cur).Domain_Word
               then
                  Push_Node (Rev, (if Cur_D < 7 then Cur_D + 1 else 7));
               end if;
            end loop;
         end;
      end loop;

      --  Append any cyclic/orphan nodes so nothing is ever lost.
      for I in 1 .. Count loop
         pragma Loop_Invariant (Out_Count <= Count);
         pragma Loop_Invariant (for all K in 1 .. Out_Count => Order (K) <= Count);
         if not Visited (I) and then Out_Count < Count then
            Visited (I) := True;
            Out_Count := Out_Count + 1;
            Order (Out_Count) := I;
            Depths (Out_Count) := 0;
         end if;
      end loop;
   end Build_Hierarchy_Order;

   procedure Compute_Floorplan_Layout
     (Order         : Order_Array;
      Count         : Zone_Count;
      Canvas_Bounds : Layout_Rect;
      Scroll_Y      : Natural;
      Rects         : out Room_Rect_Array;
      Content_H     : out Natural)
   is
      Pad       : constant Natural := 14;
      Gap_X     : constant Natural := 34;  --  room for membrane barrier strip
      Gap_Y     : constant Natural := 20;
      Card_H    : constant Natural := 152;
      Inner_W   : constant Natural :=
        (if Canvas_Bounds.W > 2 * Pad then Canvas_Bounds.W - 2 * Pad else 0);
      Cols      : constant Positive :=
        (if Inner_W >= 680 then 3 elsif Inner_W >= 340 then 2 else 1);
      Total_Gap : constant Natural := (Cols - 1) * Gap_X;
      Card_W    : constant Natural :=
        (if Inner_W > Total_Gap then (Inner_W - Total_Gap) / Cols else 120);
      Rows      : Natural;
   begin
      Rects := [others => (0, 0, 0, 0)];
      Content_H := 0;

      if Count = 0 or else Inner_W < 100 then
         return;
      end if;

      Rows := (Count + Cols - 1) / Cols;
      declare
         Raw_H : constant Natural :=
           2 * Pad + Rows * Card_H + (if Rows > 1 then (Rows - 1) * Gap_Y else 0);
      begin
         Content_H := (if Raw_H <= 16_384 then Raw_H else 16_384);
      end;

      for Pos in 1 .. Count loop
         pragma Loop_Invariant (Pos <= Max_Zones);
         declare
            Slot  : constant Zone_Index := Order (Pos);
            Col   : constant Natural := (Pos - 1) mod Cols;
            Row   : constant Natural := (Pos - 1) / Cols;
            Rel_X : constant Natural := Pad + Col * (Card_W + Gap_X);
            Rel_Y : constant Natural := Pad + Row * (Card_H + Gap_Y);
            Abs_X : constant Natural := Canvas_Bounds.X + Rel_X;
            Abs_Y : Natural;
         begin
            if Rel_Y >= Scroll_Y then
               Abs_Y := Canvas_Bounds.Y + (Rel_Y - Scroll_Y);
               Rects (Slot) := (X => Abs_X, Y => Abs_Y, W => Card_W, H => Card_H);
            elsif Rel_Y + Card_H > Scroll_Y then
               --  Partially scrolled above top edge: clip height cleanly.
               Rects (Slot) :=
                 (X => Abs_X,
                  Y => Canvas_Bounds.Y,
                  W => Card_W,
                  H => (Rel_Y + Card_H) - Scroll_Y);
            else
               Rects (Slot) := (X => 0, Y => 0, W => 0, H => 0);
            end if;
         end;
      end loop;
   end Compute_Floorplan_Layout;

   function Scale_RGB (RGB : Unsigned_32; Num, Den : Positive) return Unsigned_32 is
      R : constant Unsigned_32 := Shift_Right (RGB, 16) and 16#FF#;
      G : constant Unsigned_32 := Shift_Right (RGB, 8) and 16#FF#;
      B : constant Unsigned_32 := RGB and 16#FF#;
      N : constant Unsigned_32 := Unsigned_32 (Num);
      D : constant Unsigned_32 := Unsigned_32 (Den);
      R2 : constant Unsigned_32 := Unsigned_32'Min (255, (R * N) / D);
      G2 : constant Unsigned_32 := Unsigned_32'Min (255, (G * N) / D);
      B2 : constant Unsigned_32 := Unsigned_32'Min (255, (B * N) / D);
   begin
      return Shift_Left (R2, 16) or Shift_Left (G2, 8) or B2;
   end Scale_RGB;

   function Format_Natural (V : Natural) return String is
      Buf : String (1 .. 12) := [others => '0'];
      Pos : Positive range 1 .. 12 := 12;
      N   : Natural := V;
   begin
      if N = 0 then
         return "0";
      end if;
      while N > 0 loop
         pragma Loop_Variant (Decreases => N);
         Buf (Pos) := Character'Val (Character'Pos ('0') + (N mod 10));
         N := N / 10;
         exit when N = 0 or else Pos = 1;
         Pos := Pos - 1;
      end loop;
      declare
         Len : constant Positive range 1 .. 12 := 13 - Pos;
         Res : String (1 .. Len);
      begin
         for I in 1 .. Len loop
            Res (I) := Buf (Pos + I - 1);
         end loop;
         return Res;
      end;
   end Format_Natural;

   function Format_MiB (KiB : Unsigned_64) return String is
      MiB_U64 : constant Unsigned_64 := KiB / 1_024;
      Tenths  : constant Natural := Natural (((KiB mod 1_024) * 10) / 1_024);
   begin
      if MiB_U64 = 0 then
         if KiB = 0 then
            return "0 MiB";
         elsif KiB <= Unsigned_64 (Natural'Last) then
            return Format_Natural (Natural (KiB)) & " KiB";
         else
            return "0 MiB";
         end if;
      elsif MiB_U64 < 10 then
         return Format_Natural (Natural (MiB_U64)) & "." & Format_Natural (Tenths) & " MiB";
      elsif MiB_U64 <= Unsigned_64 (Natural'Last) then
         return Format_Natural (Natural (MiB_U64)) & " MiB";
      else
         return "9999+ MiB";
      end if;
   end Format_MiB;

   function Principal_Label (Code : Unsigned_8) return String is
     (case Code is
         when 0      => "System TCB",
         when 1      => "Machine Owner",
         when 2      => "Admin User",
         when 3      => "Standard User",
         when 4      => "Autonomous Agent",
         when 5      => "Ephemeral Guest",
         when others => "Principal");

   function Auth_Label (Code : Unsigned_8) return String is
     (case Code is
         when 0      => "None",
         when 1      => "Password / PIN",
         when 2      => "Hardware Key",
         when 3      => "Federated MFA",
         when others => "Unknown");

   procedure Compute_Venn_Layout
     (Zones : Zone_Array;
      Order : Order_Array;
      Count : Zone_Count;
      Nodes : out Node_Position_Array)
   is
      --  Generously spaced 3-column Venn grid (104 world-px gutters between
      --  columns so overlapping boundaries breathe with zero crowding):
      --    Col 0 (X = 44):  Online & Open (Internet Venn only)
      --    Col 1 (X = 344): Online & Protected (Internet ∩ Protected intersection)
      --    Col 2 (X = 644): Offline / Air-Gapped (Protected + Offline Membrane)
      --    System Core placed cleanly below all non-System Venn rows.
      Col_Rows      : array (0 .. 2) of Natural range 0 .. Max_Zones := [others => 0];
      Col_X         : constant array (0 .. 2) of World_Coord := [0 => 44, 1 => 344, 2 => 644];
      Start_Y       : constant World_Coord := 90;
      Row_Step      : constant World_Coord := 144;
      Max_User_Rows : Natural range 0 .. Max_Zones;
      Sys_Row       : Natural range 0 .. Max_Zones;
   begin
      Nodes := [others => <>];
      --  First place all non-System rooms into the 3 Venn columns.
      for Pos in 1 .. Count loop
         pragma Loop_Invariant (Pos <= Max_Zones);
         pragma Loop_Invariant (for all C in 0 .. 2 => Col_Rows (C) < Pos);
         declare
            Slot : constant Zone_Index := Order (Pos);
            Z    : Zone_Record renames Zones (Slot);
            Col  : Natural range 0 .. 2;
            Row  : Natural range 0 .. Max_Zones;
         begin
            if not Is_System_Zone (Z) then
               if not Allows_Net (Z) then
                  Col := 2;
               elsif Z.Auth_Level > 0 then
                  Col := 1;
               else
                  Col := 0;
               end if;
               Row := Col_Rows (Col);
               if Col_Rows (Col) < Max_Zones then
                  Col_Rows (Col) := Col_Rows (Col) + 1;
               end if;
               Nodes (Slot) :=
                 (X      => Col_X (Col),
                  Y      => Start_Y + World_Coord (Row) * Row_Step,
                  W      => Node_World_W,
                  H      => Node_World_H,
                  Placed => True);
            end if;
         end;
      end loop;

      --  Place System Core cleanly below ALL non-System Venn rows so the
      --  Protected bounding box never crosses over System Core!
      Max_User_Rows := Natural'Max (Col_Rows (0), Natural'Max (Col_Rows (1), Col_Rows (2)));
      Sys_Row := Max_User_Rows;
      for Pos in 1 .. Count loop
         pragma Loop_Invariant (Pos <= Max_Zones);
         pragma Loop_Invariant (Sys_Row <= Max_Zones);
         declare
            Slot      : constant Zone_Index := Order (Pos);
            Z         : Zone_Record renames Zones (Slot);
            Extra_Gap : constant World_Coord := (if Max_User_Rows > 0 then 62 else 0);
         begin
            if Is_System_Zone (Z) then
               Nodes (Slot) :=
                 (X      => Col_X (2),
                  Y      => Start_Y + World_Coord (Sys_Row) * Row_Step + Extra_Gap,
                  W      => Node_World_W,
                  H      => Node_World_H,
                  Placed => True);
               if Sys_Row < Max_Zones then
                  Sys_Row := Sys_Row + 1;
               end if;
            end if;
         end;
      end loop;
   end Compute_Venn_Layout;

   procedure Include_In_Boundary
     (B   : in out Boundary_Box;
      Pos : Node_Position)
   with Global => null
   is
      NX1 : constant Integer := Integer (Pos.X) + Integer (Pos.W);
      NY1 : constant Integer := Integer (Pos.Y) + Integer (Pos.H);
      CX1 : constant World_Coord :=
        World_Coord (Integer'Max (Integer (World_Coord'First),
                                  Integer'Min (Integer (World_Coord'Last), NX1)));
      CY1 : constant World_Coord :=
        World_Coord (Integer'Max (Integer (World_Coord'First),
                                  Integer'Min (Integer (World_Coord'Last), NY1)));
   begin
      if not B.Active then
         B.Active := True;
         B.Min_X  := Pos.X;
         B.Min_Y  := Pos.Y;
         B.Max_X  := CX1;
         B.Max_Y  := CY1;
         B.Count  := 1;
      else
         if Pos.X < B.Min_X then
            B.Min_X := Pos.X;
         end if;
         if Pos.Y < B.Min_Y then
            B.Min_Y := Pos.Y;
         end if;
         if CX1 > B.Max_X then
            B.Max_X := CX1;
         end if;
         if CY1 > B.Max_Y then
            B.Max_Y := CY1;
         end if;
         if B.Count < Max_Zones then
            B.Count := B.Count + 1;
         end if;
      end if;
   end Include_In_Boundary;

   procedure Pad_Boundary
     (B                    : in out Boundary_Box;
      Pad_L, Pad_T         : Natural;
      Pad_R, Pad_B         : Natural)
   with Global => null,
        Pre    => Pad_L <= 200 and then Pad_T <= 200
                  and then Pad_R <= 200 and then Pad_B <= 200
   is
      X0 : constant Integer := Integer (B.Min_X) - Integer (Pad_L);
      Y0 : constant Integer := Integer (B.Min_Y) - Integer (Pad_T);
      X1 : constant Integer := Integer (B.Max_X) + Integer (Pad_R);
      Y1 : constant Integer := Integer (B.Max_Y) + Integer (Pad_B);
   begin
      if not B.Active then
         return;
      end if;
      B.Min_X := World_Coord (Integer'Max (Integer (World_Coord'First), X0));
      B.Min_Y := World_Coord (Integer'Max (Integer (World_Coord'First), Y0));
      B.Max_X := World_Coord (Integer'Min (Integer (World_Coord'Last), X1));
      B.Max_Y := World_Coord (Integer'Min (Integer (World_Coord'Last), Y1));
   end Pad_Boundary;

   procedure Compute_Venn_Boundaries
     (Zones      : Zone_Array;
      Nodes      : Node_Position_Array;
      Count      : Zone_Count;
      Boundaries : out Boundary_Array)
   is
   begin
      Boundaries := [others => <>];
      for I in 1 .. Count loop
         pragma Loop_Invariant (I <= Max_Zones);
         if Nodes (I).Placed then
            declare
               Z : Zone_Record renames Zones (I);
            begin
               if Is_System_Zone (Z) then
                  Include_In_Boundary (Boundaries (Kind_Core), Nodes (I));
               else
                  if Allows_Net (Z) then
                     Include_In_Boundary (Boundaries (Kind_Internet), Nodes (I));
                  else
                     Include_In_Boundary (Boundaries (Kind_Offline), Nodes (I));
                  end if;
                  if Z.Auth_Level > 0 then
                     Include_In_Boundary (Boundaries (Kind_Protected), Nodes (I));
                  end if;
               end if;
            end;
         end if;
      end loop;

      --  Generous staggered Venn padding keeps every overlapping border and
      --  compact caption pill clearly separated with open breathing room.
      Pad_Boundary (Boundaries (Kind_Core),      18, 24, 18, 18);
      Pad_Boundary (Boundaries (Kind_Internet),  22, 26, 22, 22);
      Pad_Boundary (Boundaries (Kind_Protected), 36, 50, 36, 34);
      Pad_Boundary (Boundaries (Kind_Offline),   18, 24, 18, 18);
   end Compute_Venn_Boundaries;

   function Access_Summary (Z : Zone_Record) return String is
   begin
      if Is_System_Zone (Z) then
         return "Core system services";
      end if;
      case Z.Auth_Level is
         when 0 => return "Open at sign-in";
         when 1 => return "Passphrase or Security Key";
         when 2 => return "Security Key + touch";
         when 3 => return "Company SSO sign-in";
         when others => return "Protected room";
      end case;
   end Access_Summary;

   function Network_Summary (Z : Zone_Record) return String is
   begin
      if not Allows_Net (Z) then
         return "Offline";
      elsif Allows_LAN (Z) then
         return "Internet & local";
      else
         return "Public web only";
      end if;
   end Network_Summary;

   function Storage_Summary (Z : Zone_Record) return String is
   begin
      if Is_System_Zone (Z) then
         return "Protected system files";
      elsif Is_Ephemeral (Z) then
         return "Clears when closed";
      else
         return "Private room folder";
      end if;
   end Storage_Summary;

   function Room_Tag (Z : Zone_Record) return String is
   begin
      if Is_System_Zone (Z) then
         return "Core";
      elsif Is_Frozen (Z) then
         return "Paused";
      elsif not Allows_Net (Z) then
         return "Offline";
      elsif Is_Shielded (Z) then
         return "Isolated";
      else
         return "Online";
      end if;
   end Room_Tag;

   function Network_Label (Z : Zone_Record) return String is
   begin
      if not Allows_Net (Z) then
         return "Offline (No Network)";
      elsif Allows_LAN (Z) then
         return "Standard + LAN";
      else
         return "Public Web Only";
      end if;
   end Network_Label;

end Zones_Model;
