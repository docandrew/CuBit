pragma Ada_2022;
with Ada.Text_IO;
with Ada.Command_Line;
with Interfaces; use Interfaces;
with CuBit.Keys;
with CuBit.UI;
with CuBit.UI.Accessibility;
with CuBit.UI.Controls;
with CuBit.UI.Focus;
with CuBit.UI.Icon_Catalogs;
with CuBit.UI.Popup_Menus;
with CuBit.UI.Stock_Icons;
with CuBit.UI.Test_Audit;
with Desktop_Icons;
with Desktop_Icon_Grid;
with Desktop_Icon_Renderer;
with Desktop_Icon_Settings;
with Desktop_Icon_Types;
with Desktop_Icon_UI;

procedure Desktop_Icons_Tests is
   package UI  renames CuBit.UI;
   package Ctl renames CuBit.UI.Controls;
   package Foc renames CuBit.UI.Focus;
   package K   renames CuBit.Keys;
   package PM  renames CuBit.UI.Popup_Menus;
   package TA  renames CuBit.UI.Test_Audit;
   package G   renames Desktop_Icon_Grid;
   package R   renames Desktop_Icon_Renderer;
   package S   renames Desktop_Icon_Settings;
   package T   renames Desktop_Icon_Types;
   package U   renames Desktop_Icon_UI;

   use type G.Grid_Col, G.Grid_Row, G.Icon_Size_Preset, G.Sort_Mode;
   use type G.Desktop_Item_Kind, G.Drag_Kind;
   use type U.Modal_Outcome, Ctl.Control_ID;
   use type CuBit.UI.Icon_Catalogs.Icon_Ref;

   Checks   : Natural := 0;
   Failures : Natural := 0;

   procedure Check (Cond : Boolean; Label : String) is
   begin
      Checks := Checks + 1;
      if not Cond then
         Failures := Failures + 1;
         Ada.Text_IO.Put_Line ("FAIL: " & Label);
      end if;
   end Check;

   ---------------------------------------------------------------------------
   --  1. Desktop_Icon_Grid tests: auto-flow, snap, collision nudge, multi-
   --     select, marquee, group drag, resolution clamp, keyboard nav.
   ---------------------------------------------------------------------------
   procedure Test_Grid is
      St      : G.Grid_State;
      Outc    : G.Pointer_Outcome;
      Changed : Boolean := False;
      Hit_I   : G.Item_Count := 0;

      procedure Populate (N : Positive) is
      begin
         G.Begin_Rebuild (St);
         for I in 1 .. N loop
            declare
               Tag  : constant String := Natural'Image (I);
               Item : G.Desktop_Item;
            begin
               Item.Kind := (if I <= 3 then G.Item_Pinned_App else G.Item_Desktop_File);
               Item.Key := G.Make_Key ("item-" & Tag (Tag'First + 1 .. Tag'Last));
               Item.Label := G.Make_Label ("Item " & Tag (Tag'First + 1 .. Tag'Last));
               Item.Target := G.Make_Target ("files.app");
               Item.Icon_Token := Desktop_Icons.Icon_ID'Pos (Desktop_Icons.Files);
               Item.Uses_Stock := (I > 3);
               G.Append_Item (St, Item);
            end;
         end loop;
         G.Finish_Rebuild (St);
      end Populate;
   begin
      G.Configure_Work_Area (St, (0, 0, 1024, 720), G.Size_48);
      Populate (8);
      Check (St.Count = 8, "grid: 8 items populated");
      Check (St.Items (1).Col = 0 and then St.Items (1).Row = 0, "grid: item 1 at (0,0)");
      Check (St.Items (2).Col = 0 and then St.Items (2).Row = 1, "grid: item 2 at (0,1)");
      Check (St.Items (3).Col = 0 and then St.Items (3).Row = 2, "grid: item 3 at (0,2) column-major");
      Check (St.Items (4).Col = 0 and then St.Items (4).Row = 3, "grid: item 4 at (0,3) column-major");
      Check (St.Items (5).Col = 0 and then St.Items (5).Row = 4, "grid: item 5 at (0,4) column-major");
      Check (St.Items (6).Col = 0 and then St.Items (6).Row = 5, "grid: item 6 at (0,5) column-major");

      --  Ensure no two items share a cell.
      for I in 1 .. St.Count loop
         for J in I + 1 .. St.Count loop
            Check (St.Items (I).Col /= St.Items (J).Col or else St.Items (I).Row /= St.Items (J).Row,
                   "grid: unique cells after auto-flow");
         end loop;
      end loop;

      --  Single click selects item 1; double click activates item 1.
      declare
         B1 : constant G.G.Box := G.Icon_Box (St.Metrics, St.Items (1).Col, St.Items (1).Row);
      begin
         G.Handle_Pointer_Down (St, B1.X + 10, B1.Y + 10, 1_000, False, False, Outc);
         Check (Outc.Double_Clicked = 0 and then G.Selected_Count (St) = 1, "grid: single click selects 1");
         G.Handle_Pointer_Up (St, B1.X + 10, B1.Y + 10, Outc);
         G.Handle_Pointer_Down (St, B1.X + 12, B1.Y + 12, 1_200, False, False, Outc);
         Check (Outc.Double_Clicked = 1, "grid: double click activates item 1");
         G.Handle_Pointer_Up (St, B1.X + 12, B1.Y + 12, Outc);
      end;

      --  Ctrl+click toggles item 2 into selection.
      declare
         B2 : constant G.G.Box := G.Icon_Box (St.Metrics, St.Items (2).Col, St.Items (2).Row);
      begin
         G.Handle_Pointer_Down (St, B2.X + 10, B2.Y + 10, 2_000, True, False, Outc);
         Check (G.Selected_Count (St) = 2, "grid: ctrl+click multi-select");
         G.Handle_Pointer_Up (St, B2.X + 10, B2.Y + 10, Outc);
      end;

      --  Drag selected item 1 onto item 3's cell -> clean swap (item 1 lands at
      --  item 3's target cell, item 3 moves to item 1's origin, all positions saved).
      declare
         Orig1_C : constant G.Grid_Col := St.Items (1).Col;
         Orig1_R : constant G.Grid_Row := St.Items (1).Row;
         Orig3_C : constant G.Grid_Col := St.Items (3).Col;
         Orig3_R : constant G.Grid_Row := St.Items (3).Row;
         Orig2_C : constant G.Grid_Col := St.Items (2).Col;
         Orig2_R : constant G.Grid_Row := St.Items (2).Row;
         B1 : constant G.G.Box := G.Icon_Box (St.Metrics, Orig1_C, Orig1_R);
         B3 : constant G.G.Box := G.Icon_Box (St.Metrics, Orig3_C, Orig3_R);
      begin
         G.Clear_Selection (St);
         G.Handle_Pointer_Down (St, B1.X + 10, B1.Y + 10, 3_000, False, False, Outc);
         G.Handle_Pointer_Move (St, B3.X + 10, B3.Y + 10, Changed);
         Check (St.Drag = G.Drag_Icons and then St.Drag_Moved, "grid: drag started");
         G.Handle_Pointer_Up (St, B3.X + 10, B3.Y + 10, Outc);
         Check (Outc.Layout_Persisted, "grid: drag drop persists layout");
         Check (St.Items (1).Col = Orig3_C and then St.Items (1).Row = Orig3_R,
                "grid: dragged item lands directly on dropped target cell");
         Check (St.Items (3).Col = Orig1_C and then St.Items (3).Row = Orig1_R,
                "grid: occupied target cleanly swaps to origin cell");
         Check (St.Saved_Count = St.Count,
                "grid: drag persists all placed items so stationary icons never drift");
         --  A subsequent rebuild (e.g. new file appearing) must preserve every
         --  existing item's exact cell without shifting stationary icons.
         Populate (9);
         Check (St.Items (1).Col = Orig3_C and then St.Items (1).Row = Orig3_R
                and then St.Items (2).Col = Orig2_C and then St.Items (2).Row = Orig2_R
                and then St.Items (3).Col = Orig1_C and then St.Items (3).Row = Orig1_R,
                "grid: rebuild after drag preserves every existing icon cell");
      end;

      --  Marquee drag over empty space selects covered items; clicking empty
      --  space afterwards clears selection, focus, and hover (no stuck aura).
      G.Clear_Selection (St);
      G.Handle_Pointer_Down (St, 400, 400, 4_000, False, False, Outc);
      Check (St.Drag = G.Drag_Marquee, "grid: marquee drag starts on empty space");
      G.Handle_Pointer_Move (St, 5, 5, Changed);
      Check (G.Selected_Count (St) >= 2, "grid: marquee selects multiple items");
      G.Handle_Pointer_Up (St, 5, 5, Outc);
      G.Handle_Pointer_Down (St, 700, 500, 4_500, False, False, Outc);
      G.Handle_Pointer_Up (St, 700, 500, Outc);
      Check (G.Selected_Count (St) = 0 and then St.Focus_Index = 0 and then St.Hover_Index = 0,
             "grid: clicking empty space clears selection, focus, and hover aura");

      --  Resolution shrink clamps all coordinates inside new work area without overlap.
      G.Set_Saved_Pos (St, St.Items (1).Key, 10, 5);
      G.Configure_Work_Area (St, (0, 0, 640, 400), G.Size_64);
      Populate (8);
      for I in 1 .. St.Count loop
         Check (Natural (St.Items (I).Col) < St.Metrics.Cols
                and then Natural (St.Items (I).Row) < St.Metrics.Rows,
                "grid: clamped inside small resolution");
      end loop;

      --  Right-click selection rule + spatial keyboard navigation.
      G.Clear_Selection (St);
      declare
         B2 : constant G.G.Box := G.Icon_Box (St.Metrics, St.Items (2).Col, St.Items (2).Row);
      begin
         G.Handle_Secondary_Press (St, B2.X + 10, B2.Y + 10, Hit_I, Changed);
         Check (Hit_I = 2 and then St.Items (2).Selected, "grid: right-click selects item");
      end;
      G.Move_Focus (St, G.Nav_Down, False, Changed);
      Check (Changed and then G.Selected_Count (St) = 1, "grid: arrow navigation moves focus");
   end Test_Grid;

   ---------------------------------------------------------------------------
   --  2. Desktop_Icon_Settings tests: defaults, Pin/Unpin, codec round-trip,
   --     and malformed input resilience.
   ---------------------------------------------------------------------------
   procedure Test_Settings is
      P1, P2  : S.Layout_Prefs := S.Defaults;
      Buf     : String (1 .. S.Max_Encoded_Len) := [others => ' '];
      Len     : Natural := 0;
      Changed : Boolean := False;
   begin
      Check (P1.Pin_Count = 6, "settings: 6 curated default pinned apps");
      Check (S.Is_Pinned (P1, "files.app"), "settings: files.app pinned by default");
      Check (S.Is_Pinned (P1, "models.app"), "settings: models.app pinned by default");

      S.Pin (P1, "notes.app", Changed);
      Check (Changed and then P1.Pin_Count = 7, "settings: pin adds notes.app");
      S.Pin (P1, "notes.app", Changed);
      Check (not Changed and then P1.Pin_Count = 7, "settings: duplicate pin ignored");
      S.Unpin (P1, "models.app", Changed);
      Check (Changed and then not S.Is_Pinned (P1, "models.app"), "settings: unpin removes app");

      P1.Preset := G.Size_64;
      P1.Sort := G.Sort_By_Name;
      P1.Saved_Count := 2;
      P1.Saved (1) := (Key => G.Make_Key ("app:files.app"), Col => 3, Row => 2);
      P1.Saved (2) := (Key => G.Make_Key ("fs:Report.md"), Col => 1, Row => 4);

      S.Encode (P1, Buf, Len);
      Check (Len > 0 and then Len <= S.Max_Encoded_Len, "settings: encoded cleanly");
      S.Decode (Buf (1 .. Len), P2);
      Check (P2.Preset = G.Size_64, "settings: round-trip preset");
      Check (P2.Sort = G.Sort_By_Name, "settings: round-trip sort");
      Check (P2.Pin_Count = P1.Pin_Count, "settings: round-trip pin count");
      Check (P2.Saved_Count = 2
             and then P2.Saved (1).Col = 3 and then P2.Saved (1).Row = 2
             and then P2.Saved (2).Col = 1 and then P2.Saved (2).Row = 4,
             "settings: round-trip saved coordinates");

      --  Malformed / garbage input never crashes and yields sane defaults.
      S.Decode ("v99;size=abc;pos=bad:999,999;pins=;;;", P2);
      Check (P2.Preset = G.Size_48 and then P2.Pin_Count = 6, "settings: malformed input falls back safely");
   end Test_Settings;

   ---------------------------------------------------------------------------
   --  3. Desktop_Icon_Types tests: traversal guard & CVIF icon routing.
   ---------------------------------------------------------------------------
   procedure Test_Types is
   begin
      Check (T.Valid_Entry_Name ("Notes.md"), "types: valid entry name");
      Check (not T.Valid_Entry_Name (""), "types: reject empty entry name");
      Check (not T.Valid_Entry_Name ("."), "types: reject dot");
      Check (not T.Valid_Entry_Name (".."), "types: reject dotdot");
      Check (not T.Valid_Entry_Name ("../etc"), "types: reject slash traversal");
      Check (not T.Valid_Entry_Name ("a\b"), "types: reject backslash");
      Check (not T.Valid_Entry_Name ("bad" & ASCII.NUL & "name"), "types: reject NUL byte");

      Check (T.Zone_Desktop_Dir ("personal") = "@system/zones/personal/Desktop",
             "types: valid zone desktop dir");
      Check (T.Zone_Desktop_Dir ("../root") = "", "types: reject traversal zone slug");
      Check (T.Safe_Child_Path ("@system/zones/personal/Desktop", "Report.md")
               = "@system/zones/personal/Desktop/Report.md",
             "types: safe child path");
      Check (T.Safe_Child_Path ("@system/zones/personal/Desktop", "../secret") = "",
             "types: fail closed on child traversal");

      Check (T.Stock_Ref_For_File ("main.adb", False) = CuBit.UI.Stock_Icons.File_Ada,
             "types: .adb -> File_Ada");
      Check (T.Stock_Ref_For_File ("Projects", True) = CuBit.UI.Stock_Icons.Files,
             "types: folder -> Files");
      Check (T.Stock_Ref_For_Volume ("@usb:0") = CuBit.UI.Stock_Icons.Usb_Plug,
             "types: @usb:0 -> Usb_Plug");
      Check (T.Default_Handler_For_File ("notes.txt", False) = "text.app",
             "types: .txt -> text.app");
      Check (T.Default_Handler_For_File ("photo.qoi", False) = "photos.app",
             "types: .qoi -> photos.app");
   end Test_Types;

   ---------------------------------------------------------------------------
   --  4. Desktop_Icon_Renderer tests: CVIF warm cache + Icon_Effects +
   --     alpha transparency + Silhouette_Hit.
   ---------------------------------------------------------------------------
   procedure Test_Renderer is
      W : constant := 640;
      H : constant := 420;
      Pix : array (0 .. W * H - 1) of Unsigned_32 := [others => 0];
      Can : constant UI.Canvas :=
        (addr => Pix'Address, width => W, height => H, pitch => W * 4, others => <>);
      St  : G.Grid_State;
      Ren : R.Renderer_State;
      Non_Zero_Alpha : Natural := 0;
      Partial_Alpha  : Natural := 0;
      Zero_Alpha     : Natural := 0;
   begin
      G.Configure_Work_Area (St, (0, 0, W, H), G.Size_48);
      G.Begin_Rebuild (St);
      declare
         A, F, V : G.Desktop_Item;
      begin
         A.Kind := G.Item_Pinned_App;
         A.Key := G.Make_Key ("app:files.app");
         A.Label := G.Make_Label ("Files");
         A.Target := G.Make_Target ("files.app");
         A.Icon_Token := Desktop_Icons.Icon_ID'Pos (Desktop_Icons.Files);
         G.Append_Item (St, A);

         F.Kind := G.Item_Desktop_File;
         F.Key := G.Make_Key ("fs:main.adb");
         F.Label := G.Make_Label ("main.adb");
         F.Target := G.Make_Target ("@system/zones/personal/Desktop/main.adb");
         F.Uses_Stock := True;
         F.Zone_Accent := 16#0022_C55E#;
         G.Append_Item (St, F);

         V.Kind := G.Item_Mounted_Volume;
         V.Key := G.Make_Key ("vol:@usb:0");
         V.Label := G.Make_Label ("USB Drive 0");
         V.Target := G.Make_Target ("@usb:0");
         V.Ejectable := True;
         V.Uses_Stock := True;
         G.Append_Item (St, V);
      end;
      G.Finish_Rebuild (St);
      St.Hover_Index := 1;
      St.Items (2).Selected := True;

      R.Render (Ren, Can, St, UI.Classic, Focused => True);
      for P of Pix loop
         declare
            A : constant Unsigned_32 := Shift_Right (P, 24);
         begin
            if A > 0 then
               Non_Zero_Alpha := Non_Zero_Alpha + 1;
               if A < 255 then
                  Partial_Alpha := Partial_Alpha + 1;
               end if;
            else
               Zero_Alpha := Zero_Alpha + 1;
            end if;
         end;
      end loop;
      Check (Non_Zero_Alpha > 1_000 and then Zero_Alpha > 100_000,
             "renderer: draws icons with transparent background for Alpha_Straight");
      Check (Partial_Alpha > 200,
             "renderer: smooth straight-alpha shadows and anti-aliased edges");
      Check (R.Cache_Misses (Ren) = 3, "renderer: warm-cached 3 distinct CVIF icons");

      --  Second draw reuses warm cache without new misses.
      R.Render (Ren, Can, St, UI.Mirage, Focused => True);
      Check (R.Cache_Misses (Ren) = 3 and then R.Cache_Hits (Ren) >= 3,
             "renderer: cache hit reuses existing entries");

      declare
         IB : constant G.G.Box := G.Icon_Box (St.Metrics, St.Items (1).Col, St.Items (1).Row);
      begin
         Check (R.Silhouette_Hit (Ren, St, IB.X + IB.W / 2, IB.Y + IB.H / 2) = 1,
                "renderer: Silhouette_Hit succeeds at icon center");
      end;
   end Test_Renderer;

   ---------------------------------------------------------------------------
   --  5. Desktop_Icon_UI tests: Popup_Menus & Boxes modals audited via
   --     CuBit.UI.Test_Audit.Audit_Layout in BOTH Light and Dark themes!
   ---------------------------------------------------------------------------
   procedure Test_UI_And_Audit is
      Bg_M, It_M : PM.Model;
      Zones      : U.Zone_List;
      Sample_File : G.Desktop_Item;
      Sample_Vol  : G.Desktop_Item;
      M           : U.Modal_State;
      MW, MH      : Positive;
      Pix         : array (0 .. 500 * 400 - 1) of Unsigned_32 := [others => 0];
      A11y        : aliased CuBit.UI.Accessibility.Snapshot;
      Changed     : Boolean := False;
      Outc        : U.Modal_Outcome := U.Outcome_None;

      procedure Audit_Modal (Name : String; Th : UI.Theme) is
         Rep : TA.Layout_Audit_Result;
      begin
         U.Measure (M, 500, 400, MW, MH);
         declare
            Can : constant UI.Canvas :=
              (addr => Pix'Address, width => MW, height => MH, pitch => MW * 4, others => <>);
         begin
            U.Render (M, Can, Th, A11y'Unchecked_Access);
            Rep := TA.Audit_Layout (M.Tree, M.Controls, A11y);
            Check (TA.Healthy (Rep), "audit (" & Name & "): Layout_Healthy");
         end;
      end Audit_Modal;
   begin
      Zones (1).Label (1 .. 8) := "Personal";
      Zones (1).Len := 8;
      Zones (2).Label (1 .. 4) := "Work";
      Zones (2).Len := 4;

      U.Build_Background_Menu (Bg_M, G.Size_48, G.Sort_Manual, Can_Create_Files => True);
      Check (PM.Items (Bg_M, PM.ROOT) >= 7, "ui: background context menu populated");

      Sample_File.Kind := G.Item_Desktop_File;
      Sample_File.Label := G.Make_Label ("Design.md");
      Sample_File.Target := G.Make_Target ("@system/zones/personal/Desktop/Design.md");
      Sample_File.File_Size := 4_096;

      U.Build_Item_Menu (It_M, Sample_File, Zones, 2);
      Check (PM.Items (It_M, PM.ROOT) >= 6, "ui: file item context menu populated");

      Sample_Vol.Kind := G.Item_Mounted_Volume;
      Sample_Vol.Label := G.Make_Label ("USB Drive 0");
      Sample_Vol.Target := G.Make_Target ("@usb:0");
      Sample_Vol.Ejectable := True;
      U.Build_Item_Menu (It_M, Sample_Vol, Zones, 2);
      Check (PM.Items (It_M, PM.ROOT) >= 4, "ui: volume context menu populated");

      --  Audit all 4 modals in Light and Dark themes!
      U.Open_New_Folder (M, "Personal");
      Audit_Modal ("New_Folder Light", UI.Classic);
      Audit_Modal ("New_Folder Dark", UI.Mirage);
      U.Handle_Key (M, K.Enter, K.No_Modifiers, ASCII.CR, Changed, Outc);
      Check (Outc = U.Outcome_Create_Folder and then U.Input_Text (M) = "New Folder",
             "ui: New_Folder Enter submits default name");

      U.Open_Rename (M, Sample_File, "Personal");
      Audit_Modal ("Rename Light", UI.Classic);
      Audit_Modal ("Rename Dark", UI.Mirage);

      U.Open_Delete (M, Sample_File, "Personal");
      Check (M.Focus.Focused = Ctl.To_Control_ID (U.Key_Cancel),
             "ui: Delete confirmation defaults focus strictly to Cancel");
      Audit_Modal ("Delete Light", UI.Classic);
      Audit_Modal ("Delete Dark", UI.Mirage);
      --  Pressing Enter immediately cancels (safe default)!
      U.Handle_Key (M, K.Enter, K.No_Modifiers, ASCII.CR, Changed, Outc);
      Check (Outc = U.Outcome_Cancelled, "ui: Delete Enter on default focus cancels safely");

      U.Open_Properties (M, Sample_File, "Personal");
      Audit_Modal ("Properties Light", UI.Classic);
      Audit_Modal ("Properties Dark", UI.Mirage);
      U.Handle_Key (M, K.Escape, K.No_Modifiers, ASCII.ESC, Changed, Outc);
      Check (Outc = U.Outcome_Cancelled, "ui: Properties Escape closes modal");
   end Test_UI_And_Audit;

begin
   Test_Grid;
   Test_Settings;
   Test_Types;
   Test_Renderer;
   Test_UI_And_Audit;

   Ada.Text_IO.Put_Line
     ("desktop-icons: " & Natural'Image (Checks) & " checks," &
      Natural'Image (Failures) & " failures");
   if Failures > 0 then
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end Desktop_Icons_Tests;
