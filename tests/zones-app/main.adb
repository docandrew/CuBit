pragma Ada_2022;
with Ada.Text_IO; use Ada.Text_IO;
with Interfaces; use Interfaces;
with Domain_Control_ABI;
with Zones_Model; use Zones_Model;

procedure Main is
   package DCA renames Domain_Control_ABI;
   use type DCA.Trust_Map_Flags;

   Checks : Natural := 0;
   Failed : Natural := 0;

   procedure Check (Cond : Boolean; Label : String) is
   begin
      Checks := Checks + 1;
      if not Cond then
         Failed := Failed + 1;
         Put_Line ("FAIL: " & Label);
      end if;
   end Check;

   Z          : Zone_Array;
   Order      : Order_Array;
   Depths     : Depth_Array;
   Out_Count  : Zone_Count;
   Rects      : Room_Rect_Array;
   Content_H  : Natural;
   Canvas_R   : constant Layout_Rect := (X => 10, Y => 20, W => 720, H => 480);

   procedure Set_Lbl (Idx : Zone_Index; S : String) is
   begin
      Z (Idx).Label := [others => ' '];
      Z (Idx).Label (1 .. S'Length) := S;
      Z (Idx).Label_Len := S'Length;
   end Set_Lbl;
begin
   --  Test deployment-agnostic Server / Embedded hierarchy (zero PC zone names!):
   --  1: System (root), 2: Ingress (root), 3: Worker-A (child of Ingress),
   --  4: DB-Vault (root, offline/shielded), 5: Ops-SSO (root, Admin).
   Z (1).Domain_Word := 1;   Z (1).Parent_Word := 0; Set_Lbl (1, "System");
   Z (2).Domain_Word := 100; Z (2).Parent_Word := 0; Set_Lbl (2, "Ingress");
   Z (3).Domain_Word := 101; Z (3).Parent_Word := 100; Set_Lbl (3, "Worker-A");
   Z (4).Domain_Word := 200; Z (4).Parent_Word := 0; Set_Lbl (4, "DB-Vault");
   Z (4).Flags := DCA.TM_Flag_Active or DCA.TM_Flag_Shielded;
   Z (5).Domain_Word := 300; Z (5).Parent_Word := 0; Set_Lbl (5, "Ops-SSO");
   Z (5).Flags := DCA.TM_Flag_Active or DCA.TM_Flag_Allow_Net or DCA.TM_Flag_Allow_LAN;

   Build_Hierarchy_Order (Z, 5, Order, Depths, Out_Count);
   Check (Out_Count = 5, "DFS visits all 5 zones");
   Check (Order (1) = 1 and then Depths (1) = 0, "System at depth 0");
   Check (Order (2) = 2 and then Depths (2) = 0, "Ingress at depth 0");
   Check (Order (3) = 3 and then Depths (3) = 1, "Worker-A nested right under Ingress at depth 1");
   Check (Order (4) = 4 and then Depths (4) = 0, "DB-Vault at depth 0");
   Check (Order (5) = 5 and then Depths (5) = 0, "Ops-SSO at depth 0");

   --  Deterministic Floorplan layout fits strictly within Canvas_R with zero overlap.
   Compute_Floorplan_Layout (Order, Out_Count, Canvas_R, 0, Rects, Content_H);
   Check (Content_H > 0, "Non-zero floorplan content height");
   for I in 1 .. 5 loop
      Check (Rects (I).W >= 120 and then Rects (I).H = 152, "Room card has valid size");
      Check (Rects (I).X >= Canvas_R.X and then Rects (I).X + Rects (I).W <= Canvas_R.X + Canvas_R.W,
             "Room card horizontally within canvas bounds");
      for J in I + 1 .. 5 loop
         declare
            Overlap_X : constant Boolean :=
              Rects (I).X < Rects (J).X + Rects (J).W
              and then Rects (J).X < Rects (I).X + Rects (I).W;
            Overlap_Y : constant Boolean :=
              Rects (I).Y < Rects (J).Y + Rects (J).H
              and then Rects (J).Y < Rects (I).Y + Rects (I).H;
         begin
            Check (not (Overlap_X and then Overlap_Y), "No overlapping floorplan room cards");
         end;
      end loop;
   end loop;

   --  Color scaling, formatting, and labels.
   Check (Scale_RGB (16#204080#, 150, 100) = 16#3060C0#, "Scale_RGB lightens accurately");
   Check (Scale_RGB (16#FFFFFF#, 200, 100) = 16#FFFFFF#, "Scale_RGB clamps to 0xFFFFFF");
   Check (Format_Natural (0) = "0" and then Format_Natural (42) = "42", "Format_Natural");
   Check (Format_MiB (0) = "0 MiB" and then Format_MiB (512) = "512 KiB"
          and then Format_MiB (2048) = "2.0 MiB" and then Format_MiB (65536) = "64 MiB",
          "Format_MiB formatting");
   Check (Network_Label (Z (4)) = "Offline (No Network)"
          and then Network_Label (Z (5)) = "Standard + LAN",
          "Network_Label");

   --  Venn-diagram topology layout & overlapping boundary regions (Server/Cluster example):
   Z (2).Flags := DCA.TM_Flag_Active or DCA.TM_Flag_Allow_Net;            --  Ingress: Online, Open
   Z (3).Flags := DCA.TM_Flag_Active or DCA.TM_Flag_Allow_Net;
   Z (5).Auth_Level := 1;                                                  --  Ops-SSO: Online + Protected (Venn intersection!)
   Z (4).Auth_Level := 2;                                                  --  DB-Vault: Offline + Protected (Air-Gap Membrane)
   declare
      Nodes  : Node_Position_Array;
      Bounds : Boundary_Array;
   begin
      Compute_Venn_Layout (Z, Order, Out_Count, Nodes);
      Compute_Venn_Boundaries (Z, Nodes, Out_Count, Bounds);
      Check (Nodes (1).Placed and then Nodes (5).Placed, "All zones placed in Venn topology");
      Check (Nodes (2).X < Nodes (5).X and then Nodes (5).X < Nodes (4).X
             and then Nodes (1).X = Nodes (4).X and then Nodes (1).Y > Nodes (4).Y,
             "Compact 3-col Venn: OnlineOpen < OnlineProtected < Offline with Core below");
      Check (Bounds (Kind_Core).Active and then Bounds (Kind_Core).Count = 1, "Core boundary wraps System");
      Check (Bounds (Kind_Internet).Active and then Bounds (Kind_Internet).Count = 3,
             "Internet Venn wraps Ingress, Worker-A, Ops-SSO");
      Check (Bounds (Kind_Protected).Active and then Bounds (Kind_Protected).Count = 2,
             "Protected Venn wraps Ops-SSO and DB-Vault");
      Check (Bounds (Kind_Offline).Active and then Bounds (Kind_Offline).Count = 1,
             "Offline Membrane wraps DB-Vault");
      --  True Venn intersection: Internet and Protected overlap horizontally over Ops-SSO!
      Check (Bounds (Kind_Internet).Max_X > Bounds (Kind_Protected).Min_X
             and then Bounds (Kind_Protected).Min_X > Bounds (Kind_Internet).Min_X,
             "Internet and Protected boundaries form true overlapping Venn intersection");
      Check (Access_Summary (Z (4)) = "Security Key + touch"
             and then Network_Summary (Z (4)) = "Offline"
             and then Storage_Summary (Z (2)) = "Private room folder"
             and then Room_Tag (Z (4)) = "Offline",
             "Plain-English user-story summaries");
   end;

   Put_Line ("zones-app:" & Checks'Image & " checks," & Failed'Image & " failed");
   if Failed /= 0 then
      raise Program_Error with "zones-app test failed";
   end if;
end Main;
