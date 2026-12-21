--  Exercise the shared native widget independently of the Workbench window.
with Ada.Text_IO;
with Client_Text_Encoding;
with Client_Tooltip_Policy;
with CuBit.Keys;
with CuBit.UI; use CuBit.UI;
with CuBit.UI.Accessibility;
with CuBit.UI.Context_Help;
with CuBit.UI.Controls;
with CuBit.UI.Message_Dialogs;
with CuBit.UI.State;
with CuBit.UI.Tooltips;
with Interfaces; use Interfaces;

procedure Help_Tests is
   package H renames CuBit.UI.Context_Help;
   package T renames CuBit.UI.Tooltips;
   package S renames CuBit.UI.State;
   package A renames CuBit.UI.Accessibility;
   package Map renames CuBit.UI.Controls;
   package D renames CuBit.UI.Message_Dialogs;
   use type A.Role_Kind;
   use type D.Answer;
   Width : constant := 540;
   Height : constant := 320;
   Pixels : aliased array (1 .. Width * Height) of Color := [others => 0];
   C : constant Canvas := (addr => Pixels'Address, width => Width, height => Height,
                           pitch => Width * 4, others => <>);
   Window : constant Rect := (0, 0, Width, Height);
   Box : constant Rect := (100, 10, H.Target_Size, H.Target_Size);
   Caption : constant String := "Polling interval";
   Detail : constant String := Caption & ASCII.LF & "How often the sensor is read.";
   St : S.UI_State;
   Controls : Map.Control_Map;
   Tree : aliased A.Snapshot;
   Art : H.Cache;
   Tip : T.Tooltip;
   Tips : T.Tip_Table;
   Dialog : D.Dialog;
   Result : D.Answer;
   Damage : Rect;
   procedure Frame (Text : String := Detail; Activate : Boolean := False) is
   begin
      Map.Clear (Controls);
      T.Clear (Tips);
      S.Begin_Frame (St);
      H.Button (C, St, Controls, Tips, Dialog, Art, 1, Box, CuBit_Alloy, Text, Caption,
                Activate => Activate);
      H.Button (C, St, Controls, Tips, Dialog, Art, 2, (200, 10, 30, 30), CuBit_Alloy,
                "Another explanation", "Sensor", Summary => "Sensor preview");
      S.Finish_Frame (St);
      if D.Is_Open (Dialog) then
         D.Draw (C, Dialog, Window, CuBit_Alloy, 0, 0);
      else
         T.Draw (C, Tip, Tips, Window, CuBit_Alloy);
      end if;
   end Frame;
begin
   Map.Attach_Accessibility (Controls, Tree'Unchecked_Access);
   Frame;
   pragma Assert (Tree.Count = 2 and then A.Name_Of (Tree, 1) = Caption
                  and then Tree.Nodes (1).Role = A.Role_Button);
   pragma Assert (Map.Bounds (Controls, 1) = Box);
   T.Pointer_At (Tip, Tips, Controls, 111, 20, 0, Damage);
   T.Tick (Tip, Tips, Client_Tooltip_Policy.SHOW_DELAY_MS - 1, Damage);
   pragma Assert (not T.Visible (Tip));
   T.Tick (Tip, Tips, Client_Tooltip_Policy.SHOW_DELAY_MS, Damage);
   pragma Assert (T.Text (Tip, Tips) = Caption);
   T.Pointer_At (Tip, Tips, Controls, 211, 20, 600, Damage);
   pragma Assert (T.Text (Tip, Tips) = "Sensor preview");
   T.Dismiss (Tip, Damage);
   S.Set_Pointer (St, 110, 15, True, pressed => True);
   Frame;
   S.Set_Pointer (St, 250, 20, False, released => True);
   Frame;
   pragma Assert (not D.Is_Open (Dialog));
   S.Set_Pointer (St, 110, 15, True, pressed => True);
   Frame;
   S.Set_Pointer (St, 110, 15, False, released => True);
   Frame;
   pragma Assert (D.Is_Open (Dialog) and then D.Message (Dialog) = Detail
                  and then D.Title (Dialog) = Caption and then D.Line_Count (Dialog) = 2);
   Frame ("Changed after opening");
   pragma Assert (D.Message (Dialog) = Detail);
   declare
      R : constant Rect := D.Area (Dialog);
      X : constant Natural := R.x + R.w - D.PADDING - 10;
      Y : constant Natural := R.y + R.h - D.PADDING - 10;
   begin
      D.Handle_Pointer (Dialog, Map.Pointer_Press, X, Y, Result);
      D.Handle_Pointer (Dialog, Map.Pointer_Release, X, Y, Result);
      pragma Assert (not D.Is_Open (Dialog) and Result = D.Accepted);
   end;
   Frame (Activate => True);
   pragma Assert (D.Is_Open (Dialog));
   D.Handle_Key (Dialog, CuBit.Keys."+" (CuBit.Keys.Escape), Result);
   pragma Assert (not D.Is_Open (Dialog));
   Frame ("");
   pragma Assert (Is_Empty (Map.Bounds (Controls, 1)));
   declare
      Long : constant String := String'(1 .. 92 => 'a') & Character'Val (195) &
        Character'Val (169) & "tail";
      Short : constant String := H.Preview (Long);
   begin
      pragma Assert (Short'Length <= T.MAXIMUM_TEXT and Client_Text_Encoding.Is_UTF_8 (Short)
                     and Short (Short'Last - 2 .. Short'Last) = "...");
   end;
   Ada.Text_IO.Put_Line ("PASS contextual help, accessibility, preview, capture, modal and UTF-8");
end Help_Tests;
