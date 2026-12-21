pragma Ada_2022;
with Ada.Command_Line;
with Ada.Streams.Stream_IO;
with Ada.Text_IO; use Ada.Text_IO;
with Interfaces; use Interfaces;
with CuBit.Config_Inspection;
with CuBit.UI;
with CuBit.UI.Accessibility;
with CuBit.UI.Controls;
with CuBit.UI.State;
with CuBit.UI.Test_Audit;
with Config_Inspector_View;
with Config_Tree;

procedure View_Tests is
   package T  renames Config_Tree;
   package P  renames CuBit.Config_Inspection;
   package CV renames Config_Inspector_View;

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

   View : aliased CV.View_State;
   NL   : constant String := [1 => ASCII.LF];

   procedure Populate (V : in out CV.View_State) is
      OK : Boolean;
      Keys : constant String :=
        "desktop.background.mode" & NL &
        "desktop.background.primary" & NL &
        "desktop.screensaver.timeout" & NL &
        "desktop.theme" & NL &
        "display.scale" & NL &
        "power.profile" & NL &
        "power.protection.auto_efficiency" & NL &
        "power.protection.efficiency_percent" & NL &
        "power.protection.restore_percent" & NL &
        "trust.policy" & NL &
        "trust.zone.work" & NL &
        "wifi.network.home.passphrase";
      Sample_Val : constant String :=
        "(Trust_Zone" & NL &
        "  label      => ""Work""" & NL &
        "  principal  => Zone_Principal.Standard_User" & NL &
        "  shielded   => true" & NL &
        "  network    => (Zone_Net profile => Public_Web, lan => false)" & NL &
        "  unlock     => (Zone_Unlock auth => Zone_Auth.Hardware_Key))";
   begin
      T.Load (V.Model, Keys, OK);
      Check (OK, "Sample config tree loads cleanly");
      V.Loaded := True;
      V.Load_Status := P.OK;
      V.Selected := T.Find (V.Model, "trust.zone.work");
      V.Value_Status := P.OK;
      V.Value.Length := Sample_Val'Length;
      V.Value.Data (1 .. Sample_Val'Length) := Sample_Val;
      CV.Rebuild_Rows (V);
   end Populate;

   procedure Audit_Shot
     (W, H     : Positive;
      Theme    : CuBit.UI.Theme;
      Label    : String;
      PPM_Path : String := "")
   is
      use type Ada.Streams.Stream_Element_Offset;
      FB    : array (0 .. W * H - 1) of Unsigned_32 := [others => 16#FF000000#];
      C     : constant CuBit.UI.Canvas :=
        (addr => FB'Address, width => W, height => H, pitch => W * 4,
         clip => (0, 0, W, H), others => <>);
      UI_St : CuBit.UI.State.UI_State;
      Map   : CuBit.UI.Controls.Control_Map;
      Tree  : aliased CuBit.UI.Accessibility.Snapshot;
      Aud   : CuBit.UI.Test_Audit.Layout_Audit_Result;
   begin
      CuBit.UI.Accessibility.Reset (Tree);
      CuBit.UI.Controls.Attach_Accessibility (Map, Tree'Unchecked_Access);
      CuBit.UI.Reset_Truncation_Audit (Enable => True);
      CuBit.UI.State.Begin_Frame (UI_St);
      CV.Render (View, C, UI_St, Map, (0, 0, W, H), Theme);
      CuBit.UI.State.Finish_Frame (UI_St);
      Aud := CuBit.UI.Test_Audit.Audit_Layout (View.Layout, Map, Tree);
      Check
        (CuBit.UI.Test_Audit.Healthy (Aud),
         Label & " (" & CuBit.UI.Test_Audit.Layout_Audit_Summary (Aud) & ")");
      if PPM_Path'Length > 0 then
         declare
            package SIO renames Ada.Streams.Stream_IO;
            File   : SIO.File_Type;
            W_Img  : constant String := Positive'Image (W);
            H_Img  : constant String := Positive'Image (H);
            Header : constant String :=
              "P6" & ASCII.LF & W_Img (W_Img'First + 1 .. W_Img'Last) & " "
              & H_Img (H_Img'First + 1 .. H_Img'Last) & ASCII.LF & "255" & ASCII.LF;
            Row    : Ada.Streams.Stream_Element_Array (1 .. Ada.Streams.Stream_Element_Offset (W * 3));
         begin
            SIO.Create (File, SIO.Out_File, PPM_Path);
            for Ch of Header loop
               Ada.Streams.Stream_Element_Array'Write
                 (SIO.Stream (File), [1 => Ada.Streams.Stream_Element (Character'Pos (Ch))]);
            end loop;
            for Y in 0 .. H - 1 loop
               for X in 0 .. W - 1 loop
                  declare
                     P    : constant Unsigned_32 := FB (Y * W + X);
                     Base : constant Ada.Streams.Stream_Element_Offset :=
                       Ada.Streams.Stream_Element_Offset (X * 3);
                  begin
                     Row (Base + 1) := Ada.Streams.Stream_Element (Shift_Right (P, 16) and 16#FF#);
                     Row (Base + 2) := Ada.Streams.Stream_Element (Shift_Right (P, 8) and 16#FF#);
                     Row (Base + 3) := Ada.Streams.Stream_Element (P and 16#FF#);
                  end;
               end loop;
               Ada.Streams.Stream_Element_Array'Write (SIO.Stream (File), Row);
            end loop;
            SIO.Close (File);
         end;
      end if;
   end Audit_Shot;

   Edit_OK : Boolean;
begin
   CV.Initialize (View);
   Populate (View);

   --  1. Tree filter & counts
   Check (T.Leaf_Count (View.Model, 1) = 12, "Leaf_Count(Machine) = 12");
   Check (T.Child_Count (View.Model, 1) = 5, "Child_Count(Machine) = 5 top namespaces");
   Check (T.Visible_Filtered (View.Model, "power").Count = 7, "Filter 'power' returns Machine + power + protection + 4 leaves");
   Check (T.Visible_Filtered (View.Model, "nonexistent").Count = 0, "Filter 'nonexistent' returns 0 rows");

   --  2. Setting state (Light & Dark, 860x560 & 640x420)
   Audit_Shot
     (860, 560, CuBit.UI.CuBit_Alloy, "Setting Light 860x560",
      PPM_Path => (if Ada.Command_Line.Argument_Count >= 1 then Ada.Command_Line.Argument (1) else ""));
   Audit_Shot (860, 560, CuBit.UI.CuBit_Alloy_Dark, "Setting Dark 860x560");
   Audit_Shot (640, 420, CuBit.UI.CuBit_Alloy,      "Setting Light 640x420");

   --  3. Secret state
   View.Selected := T.Find (View.Model, "wifi.network.home.passphrase");
   View.Value_Status := P.Secret;
   View.Value := (others => <>);
   Audit_Shot (860, 560, CuBit.UI.CuBit_Alloy,      "Secret Light 860x560");
   Audit_Shot (640, 420, CuBit.UI.CuBit_Alloy_Dark, "Secret Dark 640x420");

   --  4. Namespace & Machine context states
   View.Selected := T.Find (View.Model, "power");
   View.Value_Status := P.OK;
   Audit_Shot (860, 560, CuBit.UI.CuBit_Alloy,      "Namespace Light 860x560");
   View.Selected := 1;
   Audit_Shot (860, 560, CuBit.UI.CuBit_Alloy_Dark, "Machine Dark 860x560");

   --  5. Active filter + Stale state
   CV.Filter_Edits.Initialize (View.Filter_Edit, "power", Edit_OK);
   View.Load_Status := P.Unavailable;
   CV.Rebuild_Rows (View);
   Audit_Shot (860, 560, CuBit.UI.CuBit_Alloy,      "Filtered+Stale Light 860x560");
   Audit_Shot (640, 420, CuBit.UI.CuBit_Alloy_Dark, "Filtered+Stale Dark 640x420");

   Put_Line ("config-inspector view tests:" & Passed'Image & " passed," & Failed'Image & " failed");
   if Failed > 0 then
      raise Program_Error;
   end if;
end View_Tests;
