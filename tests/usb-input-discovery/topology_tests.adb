with Ada.Text_IO;
with Interfaces; use Interfaces;
with XHCI_Topology; use XHCI_Topology;
procedure Topology_Tests is
   Hub : constant Path := Root (1, High_Speed);
   Mouse, Keyboard, Nested, Leaf, Rejected : Path;
   Result : Attach_Result;
begin
   pragma Assert (Route_String (Hub) = 0 and TT_Context (Hub) = 0 and Depth (Hub) = 0);
   Child (Hub, 7, 1, Full_Speed, Mouse, Result);
   pragma Assert (Result = Attached and Route_String (Mouse) = 1 and Depth (Mouse) = 1);
   pragma Assert (TT_Context (Mouse) = 16#0107#);
   Child (Hub, 7, 4, Full_Speed, Keyboard, Result);
   pragma Assert (Result = Attached and Route_String (Keyboard) = 4);
   pragma Assert (TT_Context (Keyboard) = 16#0407#);
   -- A full-speed hub retains the ancestor high-speed translator identity.
   Child (Hub, 7, 2, Full_Speed, Nested, Result);
   Child (Nested, 8, 3, Low_Speed, Leaf, Result);
   pragma Assert (Result = Attached and Route_String (Leaf) = 16#32# and Depth (Leaf) = 2);
   pragma Assert (TT_Context (Leaf) = 16#0207#);
   for Port in Port_Number loop
      Child (Hub, 255, Port, Full_Speed, Leaf, Result);
      pragma Assert (Result = Attached);
      pragma Assert (Route_String (Leaf) = Unsigned_32 (Natural'Min (Port, 15)));
      pragma Assert (TT_Context (Leaf) = Unsigned_32 (Port) * 256 + 255);
   end loop;
   Nested := Hub;
   for Level in 1 .. 5 loop
      Child (Nested, 7, 15, High_Speed, Leaf, Result);
      pragma Assert (Result = Attached and TT_Context (Leaf) = 0 and Depth (Leaf) = Level);
      Nested := Leaf;
   end loop;
   pragma Assert (Route_String (Nested) = 16#F_FFFF#);
   Child (Nested, 7, 1, Full_Speed, Rejected, Result);
   pragma Assert (Result = Depth_Exceeded);
   Child (Mouse, 7, 1, High_Speed, Rejected, Result);
   pragma Assert (Result = Unsupported_Speed);
   Child (Hub, 7, 1, Super_Speed, Rejected, Result);
   pragma Assert (Result = Unsupported_Speed);

   --  SuperSpeed hub topology: only SuperSpeed children, never sets TT fields.
   declare
      SS_Hub : constant Path := Root (3, Super_Speed);
      SS_Child, SS_Tier2 : Path;
   begin
      pragma Assert (Depth (SS_Hub) = 0 and Route_String (SS_Hub) = 0 and TT_Context (SS_Hub) = 0);
      Child (SS_Hub, 1, 2, Super_Speed, SS_Child, Result);
      pragma Assert (Result = Attached and Root_Port (SS_Child) = 3);
      pragma Assert (Route_String (SS_Child) = 2 and TT_Context (SS_Child) = 0);
      pragma Assert (Depth (SS_Child) = 1 and Device_Speed (SS_Child) = Super_Speed);
      Child (SS_Child, 2, 4, Super_Speed, SS_Tier2, Result);
      pragma Assert (Result = Attached and Root_Port (SS_Tier2) = 3);
      pragma Assert (Route_String (SS_Tier2) = 16#42# and TT_Context (SS_Tier2) = 0);
      pragma Assert (Depth (SS_Tier2) = 2);
      --  USB2 children cannot attach under a SuperSpeed hub.
      Child (SS_Hub, 1, 1, High_Speed, Rejected, Result);
      pragma Assert (Result = Unsupported_Speed);
      Child (SS_Hub, 1, 1, Full_Speed, Rejected, Result);
      pragma Assert (Result = Unsupported_Speed);
      Child (SS_Hub, 1, 1, Low_Speed, Rejected, Result);
      pragma Assert (Result = Unsupported_Speed);
      --  Depth limit of 5 tiers also applies to SuperSpeed hubs.
      Nested := SS_Hub;
      for Level in 1 .. 5 loop
         Child (Nested, Level, Level, Super_Speed, Leaf, Result);
         pragma Assert (Result = Attached and TT_Context (Leaf) = 0 and Depth (Leaf) = Level);
         Nested := Leaf;
      end loop;
      pragma Assert (Route_String (Nested) = 16#5_4321#);
      Child (Nested, 6, 1, Super_Speed, Rejected, Result);
      pragma Assert (Result = Depth_Exceeded);
   end;
   Ada.Text_IO.Put_Line ("PASS: USB2 and SuperSpeed routes, TT inheritance and depth limits");
end Topology_Tests;
