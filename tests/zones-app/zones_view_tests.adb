pragma Ada_2022;
with Ada.Text_IO; use Ada.Text_IO;
with Interfaces; use Interfaces;
with CuBit.UI;
with CuBit.UI.Accessibility;
with CuBit.UI.Controls;
with CuBit.UI.State;
with CuBit.UI.Test_Audit;
with Domain_Control_ABI;
with Zones_Model;
with Zones_View;

procedure Zones_View_Tests is
   package DCA renames Domain_Control_ABI;
   package M   renames Zones_Model;
   package ZV  renames Zones_View;
   use type DCA.Trust_Map_Flags, ZV.Modal_Mode;

   Passed : Natural := 0;
   Failed : Natural := 0;

   procedure Check (Cond : Boolean; Name : String) is
   begin
      if Cond then
         Passed := Passed + 1;
      else
         Failed := Failed + 1;
         Put_Line ("FAIL: " & Name);
      end if;
   end Check;

   procedure Set_Str (Dst : out String; Len : out Natural; Src : String) is
      N : constant Natural := Natural'Min (Dst'Length, Src'Length);
   begin
      Dst := [others => ' '];
      Len := N;
      if N > 0 then
         Dst (Dst'First .. Dst'First + N - 1) := Src (Src'First .. Src'First + N - 1);
      end if;
   end Set_Str;

   View : aliased ZV.View_State;

   procedure Populate (V : in out ZV.View_State) is
      procedure Set_Proc (Z : in out M.Zone_Record; Idx : M.Room_Proc_Index; Name : String; KiB : Unsigned_64) is
      begin
         Z.Procs (Idx).PID := Unsigned_64 (Idx * 10);
         Set_Str (Z.Procs (Idx).Name, Z.Procs (Idx).Name_Len, Name);
         Z.Procs (Idx).Mem_KiB := KiB;
      end Set_Proc;
   begin
      V.Has_Control := True;
      V.Has_Log_Observer := True;
      Set_Str (V.Policy_Text, V.Policy_Len, "Policy: Standard");
      V.Zone_Count := 5;

      V.Zones (1).Domain_Word := 1;
      V.Zones (1).Accent_RGB  := 16#475569#;
      V.Zones (1).Auth_Flags  := DCA.Auth_Flag_Is_System;
      V.Zones (1).Process_Count := 14;
      V.Zones (1).Memory_KiB  := 94 * 1_024;
      Set_Str (V.Zones (1).Label, V.Zones (1).Label_Len, "System");
      Set_Str (V.Zones (1).Storage_Root, V.Zones (1).Storage_Root_Len, "/system");
      V.Zones (1).Proc_Count := 2;
      Set_Proc (V.Zones (1), 1, "procmgr.svc", 14_336);
      Set_Proc (V.Zones (1), 2, "desktop.svc", 38_912);

      V.Zones (2).Domain_Word := 2;
      V.Zones (2).Parent_Word := 1;
      V.Zones (2).Accent_RGB  := 16#2563EB#;
      V.Zones (2).Flags       := DCA.TM_Flag_Allow_Net or DCA.TM_Flag_Allow_LAN;
      V.Zones (2).Process_Count := 3;
      V.Zones (2).Memory_KiB  := 186 * 1_024;
      Set_Str (V.Zones (2).Label, V.Zones (2).Label_Len, "Home");
      Set_Str (V.Zones (2).Storage_Root, V.Zones (2).Storage_Root_Len, "/home");
      V.Zones (2).Proc_Count := 2;
      Set_Proc (V.Zones (2), 1, "ladybird.app", 131_072);
      Set_Proc (V.Zones (2), 2, "files.app", 24_576);

      V.Zones (3).Domain_Word := 3;
      V.Zones (3).Parent_Word := 1;
      V.Zones (3).Accent_RGB  := 16#0D9488#;
      V.Zones (3).Flags       := DCA.TM_Flag_Allow_Net or DCA.TM_Flag_Shielded;
      V.Zones (3).Auth_Level  := 2;
      V.Zones (3).Subdomain_Budget := 2;
      V.Zones (3).Process_Count := 2;
      V.Zones (3).Memory_KiB  := 142 * 1_024;
      Set_Str (V.Zones (3).Label, V.Zones (3).Label_Len, "Work");
      Set_Str (V.Zones (3).Storage_Root, V.Zones (3).Storage_Root_Len, "/work");
      V.Zones (3).Proc_Count := 2;
      Set_Proc (V.Zones (3), 1, "mail.app", 81_920);
      Set_Proc (V.Zones (3), 2, "cussh.app", 28_672);

      V.Zones (4).Domain_Word := 4;
      V.Zones (4).Parent_Word := 1;
      V.Zones (4).Accent_RGB  := 16#DC2626#;
      V.Zones (4).Flags       := DCA.TM_Flag_Shielded;
      V.Zones (4).Auth_Level  := 2;
      V.Zones (4).Process_Count := 1;
      V.Zones (4).Memory_KiB  := 32 * 1_024;
      Set_Str (V.Zones (4).Label, V.Zones (4).Label_Len, "Vault");
      Set_Str (V.Zones (4).Storage_Root, V.Zones (4).Storage_Root_Len, "/vault");
      V.Zones (4).Proc_Count := 1;
      Set_Proc (V.Zones (4), 1, "secrets.app", 32_768);

      V.Zones (5).Domain_Word := 5;
      V.Zones (5).Parent_Word := 3;
      V.Zones (5).Accent_RGB  := 16#D97706#;
      V.Zones (5).Flags       := DCA.TM_Flag_Allow_Net or DCA.TM_Flag_Frozen;
      V.Zones (5).Auth_Flags  := DCA.Auth_Flag_Ephemeral;
      Set_Str (V.Zones (5).Label, V.Zones (5).Label_Len, "Sandbox");
      Set_Str (V.Zones (5).Storage_Root, V.Zones (5).Storage_Root_Len, "/tmp/sandbox");

      V.Template_Count := 3;
      Set_Str (V.Templates (1).Label, V.Templates (1).Label_Len, "Standard");
      Set_Str (V.Templates (2).Label, V.Templates (2).Label_Len, "Work");
      Set_Str (V.Templates (3).Label, V.Templates (3).Label_Len, "Vault");

      V.Audit_Count := 2;
      V.Audit_Rows (1).Is_Trust := True;
      Set_Str (V.Audit_Rows (1).Text, V.Audit_Rows (1).Text_Len, "trust: unlocked Work via hardware key");
      V.Audit_Rows (2).Is_Trust := True;
      Set_Str (V.Audit_Rows (2).Text, V.Audit_Rows (2).Text_Len, "trust: paused Sandbox domain");

      M.Build_Hierarchy_Order (V.Zones, V.Zone_Count, V.Order, V.Depths, V.Order_Count);
      M.Compute_Venn_Layout (V.Zones, V.Order, V.Order_Count, V.Node_Pos);
      M.Compute_Venn_Boundaries (V.Zones, V.Node_Pos, V.Zone_Count, V.Venn_Bounds);
      V.Selected_Idx := 3;
      V.Selected_Word := 3;
      Set_Str (V.Wipe_Target_Label, V.Wipe_Target_Len, "Sandbox");
   end Populate;

   procedure Audit_Shot
     (Mode   : ZV.View_Mode;
      Modal  : ZV.Modal_Mode;
      Audit  : Boolean;
      W, H   : Positive;
      Theme  : CuBit.UI.Theme;
      Label  : String)
   is
      FB    : array (0 .. W * H - 1) of Unsigned_32 := [others => 16#FF000000#];
      C     : constant CuBit.UI.Canvas :=
        (addr => FB'Address, width => W, height => H, pitch => W * 4,
         clip => (0, 0, W, H), others => <>);
      UI_St : CuBit.UI.State.UI_State;
      Map   : CuBit.UI.Controls.Control_Map;
      Tree  : aliased CuBit.UI.Accessibility.Snapshot;
      Aud   : CuBit.UI.Test_Audit.Layout_Audit_Result;
   begin
      View.Current_View := Mode;
      View.Active_Modal := Modal;
      View.Audit_Open := Audit;
      View.Auto_Fit_Pending := True;
      CuBit.UI.Accessibility.Reset (Tree);
      CuBit.UI.Controls.Attach_Accessibility (Map, Tree'Unchecked_Access);
      CuBit.UI.Reset_Truncation_Audit (Enable => True);
      CuBit.UI.State.Begin_Frame (UI_St);
      ZV.Render (View, C, UI_St, Map, (0, 0, W, H), Theme);
      CuBit.UI.State.Finish_Frame (UI_St);
      if Modal = ZV.No_Modal then
         Aud := CuBit.UI.Test_Audit.Audit_Layout (View.Main_Tree, Map, Tree);
      else
         Aud := CuBit.UI.Test_Audit.Audit_Layout (View.Modal_Tree, Map, Tree);
      end if;
      Check
        (CuBit.UI.Test_Audit.Healthy (Aud),
         Label & " (" & CuBit.UI.Test_Audit.Layout_Audit_Summary (Aud) & ")");
   end Audit_Shot;
begin
   ZV.Initialize (View);
   Populate (View);

   Check (ZV.Zone_Slug ("Work / Mail") = "work-mail", "Zone_Slug normalizes label");
   Check (ZV.Format_Zone_CCL (View, 3)'Length > 80, "Format_Zone_CCL renders declarative config");
   Check (ZV.Build_Menu_Model (View).Menu_Count = 3, "Build_Menu_Model has 3 menus");

   --  Audit all 3 views in Light & Dark at default (1080x690) and min (820x540)
   for Mode in ZV.View_Mode loop
      Audit_Shot (Mode, ZV.No_Modal, False, 1_080, 690, CuBit.UI.CuBit_Alloy,      "Light 1080x690 " & Mode'Image);
      Audit_Shot (Mode, ZV.No_Modal, False, 1_080, 690, CuBit.UI.CuBit_Alloy_Dark, "Dark 1080x690 "  & Mode'Image);
      Audit_Shot (Mode, ZV.No_Modal, False, 820,   540, CuBit.UI.CuBit_Alloy,      "Light 820x540 "  & Mode'Image);
   end loop;

   --  Audit Drawer open + all 3 Modals
   Audit_Shot (ZV.Floorplan_View, ZV.No_Modal,          True,  1_080, 690, CuBit.UI.CuBit_Alloy,      "Audit open Light 1080x690");
   Audit_Shot (ZV.Floorplan_View, ZV.No_Modal,          True,  820,   540, CuBit.UI.CuBit_Alloy_Dark, "Audit open Dark 820x540");
   Audit_Shot (ZV.Floorplan_View, ZV.New_Zone_Modal,    False, 1_080, 690, CuBit.UI.CuBit_Alloy,      "New Zone modal Light 1080x690");
   Audit_Shot (ZV.Floorplan_View, ZV.New_Zone_Modal,    False, 1_080, 690, CuBit.UI.CuBit_Alloy_Dark, "New Zone modal Dark 1080x690");
   Audit_Shot (ZV.Floorplan_View, ZV.Details_Modal,     False, 1_080, 690, CuBit.UI.CuBit_Alloy,      "Details modal Light 1080x690");
   Audit_Shot (ZV.Floorplan_View, ZV.Wipe_Confirm_Modal, False, 1_080, 690, CuBit.UI.CuBit_Alloy,     "Wipe modal Light 1080x690");

   Put_Line ("zones-view tests:" & Passed'Image & " passed," & Failed'Image & " failed");
   if Failed > 0 then
      raise Program_Error;
   end if;
end Zones_View_Tests;
