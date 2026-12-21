pragma Ada_2022;
with Ada.Text_IO; use Ada.Text_IO;
with Interfaces; use Interfaces;
with CuBit.CPU_Power;
with CuBit.Keys;
with CuBit.Power_Sources;
with CuBit.UI;
with CuBit.UI.Accessibility;
with CuBit.UI.Controls;
with CuBit.UI.State;
with CuBit.UI.Test_Audit;
with Power_App_View;

procedure Power_App_Tests is
   package PS renames CuBit.Power_Sources;
   package CP renames CuBit.CPU_Power;
   package PV renames Power_App_View;
   package K  renames CuBit.Keys;
   use type PV.Host_Action;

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

   View : aliased PV.View_State;

   function Make_Name (S : String) return PS.Source_Name is
      R : PS.Source_Name;
      N : constant Natural := Natural'Min (S'Length, PS.Name_Capacity);
   begin
      R.Length := N;
      for I in 1 .. N loop
         R.Text (I) := S (S'First + I - 1);
      end loop;
      return R;
   end Make_Name;

   procedure Populate_Sample (V : in out PV.View_State) is
   begin
      V.Sources_Available := True;
      V.Summary :=
        (Runs_On => PS.Mains,
         Sources => 2,
         Low     => PS.Clear,
         others  => <>);
      V.Source_Count := 2;
      V.Sources (1) :=
        (Kind  => PS.AC_Adapter,
         State => PS.Online,
         Name  => Make_Name ("AC Adapter"),
         Fresh => PS.Fresh,
         others => <>);
      V.Sources (2) :=
        (Kind          => PS.Internal_Battery,
         State         => PS.Charging,
         Name          => Make_Name ("BAT0"),
         Fresh         => PS.Fresh,
         Charge        => (Known => True, Value => 840),
         Left          => (Kind => PS.To_Full, Seconds => 2_520),
         Rate          => (Known => True, Value => 18_400),
         Voltage       => (Known => True, Value => 12_480),
         Energy_Now    => (Known => True, Value => 48_300),
         Energy_Full   => (Known => True, Value => 57_500),
         Energy_Design => (Known => True, Value => 60_000),
         others        => <>);
      V.Perf_Available := True;
      V.Perf_Info :=
        (HWP_Supported   => True,
         HWP_Active      => True,
         Turbo_Supported => True,
         Turbo_Enabled   => True,
         Profile         => CP.ABI.Balanced,
         Min_MHz         => 800,
         Base_MHz        => 1_800,
         Max_MHz         => 4_400,
         Effective_MHz   => 2_600,
         Online_CPUs     => 12,
         others          => <>);
      PV.Rebuild_Graph (V);
   end Populate_Sample;

   procedure Audit_Shot
     (Sel   : Natural;
      W, H  : Positive;
      Theme : CuBit.UI.Theme;
      Label : String)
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
      View.Selected_Node := Sel;
      View.Detail_Scroll := 0;
      CuBit.UI.Accessibility.Reset (Tree);
      CuBit.UI.Controls.Attach_Accessibility (Map, Tree'Unchecked_Access);
      CuBit.UI.Reset_Truncation_Audit (Enable => True);
      CuBit.UI.State.Begin_Frame (UI_St);
      PV.Render (View, C, UI_St, Map, (0, 0, W, H), (0, 0, W, H), Theme);
      CuBit.UI.State.Finish_Frame (UI_St);
      Aud := CuBit.UI.Test_Audit.Audit_Layout (View.Layout, Map, Tree);
      Check
        (CuBit.UI.Test_Audit.Healthy (Aud),
         Label & " (" & CuBit.UI.Test_Audit.Layout_Audit_Summary (Aud) & ")");
   end Audit_Shot;
begin
   PV.Initialize (View);
   Populate_Sample (View);

   --  1. Spinner step & threshold parsing
   Check (PV.Step_Value (30, PV.EFF_THRESHOLDS, True) = 50, "eff threshold steps up 30 -> 50");
   Check (PV.Step_Value (30, PV.EFF_THRESHOLDS, False) = 20, "eff threshold steps down 30 -> 20");
   Check (PV.Step_Value (10, PV.LOW_THRESHOLDS, True) = 15, "low threshold steps up 10 -> 15");
   Check (PV.Parse_Charge_Step ("32", 30, PV.EFF_THRESHOLDS) = 30, "parse charge snaps to nearest step");
   Check (View.Graph.Node_Total = 3, "topology graph has AC + BAT0 + This Machine");

   --  2. Keyboard shortcuts
   declare
      Handled : Boolean;
      Act     : PV.Host_Action;
      None    : constant K.Modifier_Set := [others => False];
      Ctrl    : constant K.Modifier_Set := [K.Ctrl => True, others => False];
   begin
      PV.Handle_Key (View, K.Digit_3, None, Handled, Act);
      Check (Handled and then Act = PV.Action_Apply_Profile and then View.Profile_Choice = 2,
             "Digit 3 selects Performance profile");
      PV.Handle_Key (View, K.Digit_2, None, Handled, Act);
      Check (Handled and then View.Profile_Choice = 1, "Digit 2 selects Balanced profile");
      PV.Handle_Key (View, K.F5, None, Handled, Act);
      Check (Handled and then Act = PV.Action_Refresh, "F5 triggers Refresh");
      PV.Handle_Key (View, K.Q, Ctrl, Handled, Act);
      Check (Handled and then Act = PV.Action_Close, "Ctrl+Q triggers Close");
   end;

   --  3. HIG Layout_Healthy audit across nodes, sizes, Light & Dark themes
   for Sel in 1 .. 3 loop
      Audit_Shot (Sel, 920, 660, CuBit.UI.CuBit_Alloy,      "Light 920x660 node" & Sel'Image);
      Audit_Shot (Sel, 920, 660, CuBit.UI.CuBit_Alloy_Dark, "Dark 920x660 node"  & Sel'Image);
      Audit_Shot (Sel, 680, 540, CuBit.UI.CuBit_Alloy,      "Light 680x540 node" & Sel'Image);
   end loop;

   --  Test disabled Auto-Efficiency + enabled Low-Power Guard state
   View.Auto_Eff_On_Battery := False;
   View.Protection_Enabled := True;
   Audit_Shot (2, 920, 660, CuBit.UI.CuBit_Alloy,      "Guard-on Light 920x660");
   Audit_Shot (2, 680, 540, CuBit.UI.CuBit_Alloy_Dark, "Guard-on Dark 680x540");
   Check (PV.Details_Clipboard_Text (View)'Length > 40, "clipboard details text populated");

   Put_Line ("power-app tests:" & Passed'Image & " passed," & Failed'Image & " failed");
   if Failed > 0 then
      raise Program_Error;
   end if;
end Power_App_Tests;
