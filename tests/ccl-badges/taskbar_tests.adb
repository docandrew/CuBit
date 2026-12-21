with Ada.Text_IO; use Ada.Text_IO;
with Interfaces; use Interfaces;
with CuBit.Desktop_Protocol; use CuBit.Desktop_Protocol;
with CuBit.UI;
with CuBit.UI.Taskbar;
with CuBit.UI.Icon_Badges;

procedure Taskbar_Tests is
   package T renames CuBit.UI.Taskbar;
   package B renames CuBit.UI.Icon_Badges;
   Items : T.Tray;
   Changed : Boolean;
   Result : Status_Code;
   Wire : Wire_Message;
   type Image is array (1 .. 160 * 32) of CuBit.UI.Color;
   Pixels : aliased Image := [others => 0];
   Prev : Image := Pixels;
   C : constant CuBit.UI.Canvas :=
     (addr => Pixels'Address, width => 160, height => 32, pitch => 160 * 4, others => <>);
   procedure Publish
     (Id : Live_Surface_Name; Owner : Unsigned_64; Name : String; Badge : B.Badge;
      Expected : Status_Code := Success; Update : Boolean := True)
   is
      Request : constant Taskbar_Request := T.Snapshot (Id, Name, Badge);
      Decoded : constant Taskbar_Decoding := Decode_Taskbar (Encode_Taskbar (Request));
   begin
      pragma Assert (Decoded = (True, Request));
      T.Publish (Items, Decoded.Value, Owner, Result, Changed);
      pragma Assert (Result = Expected and Changed = Update);
   end Publish;
   Mark : constant B.Badge := (Form => B.Count, Value => 1234, others => <>);
begin
   declare
      Item : Taskbar_Request :=
        (Surface => 73, Name => "temp-monitor", Length => 12, Kind => Percent,
         Value => 100, Omit => True, Anchor => 4, Fill => 255, others => <>);
   begin
      for K in Taskbar_Kind loop
         Item.Kind := K;
         Item.Value := (case K is when Percent => 100, when Symbol => 33,
                          when Unread => Natural'Last, when others => 0);
         pragma Assert (Decode_Taskbar (Encode_Taskbar (Item)) = (True, Item));
      end loop;
      Item := (Surface => 1, others => <>);
      pragma Assert (Decode_Taskbar (Encode_Taskbar (Item)) = (True, Item));
      Wire := Encode_Taskbar (Item); Wire.Words (0) := 0;
      pragma Assert (not Decode_Taskbar (Wire).Valid);
      Wire := Encode_Taskbar (Item); Wire.Words (1) := 16#610062#;
      pragma Assert (not Decode_Taskbar (Wire).Valid);
      Wire := Encode_Taskbar (Item); Wire.Words (3) := Unsigned_64'Last;
      pragma Assert (not Decode_Taskbar (Wire).Valid);
      Wire := Encode_Taskbar (Item); Wire.Length := 3;
      pragma Assert (not Decode_Taskbar (Wire).Valid);
      Wire := Encode_Taskbar (Item); Wire.Flags := 1;
      pragma Assert (not Decode_Taskbar (Wire).Valid);
   end;
   Publish (1, 11, "alarm", Mark);
   pragma Assert (T.Description (Items, 1) = "alarm 1234");
   Publish (1, 11, "alarm", Mark, Success, False);
   Publish (1, 12, "", B.No_Badge, Denied, False);
   Publish (2, 11, "alarm", Mark, Resources_Exhausted, False);
   Publish (1, 11, "not-a-symbol", Mark, Invalid_Request, False);
   pragma Assert (T.Description (Items, 1) = "alarm 1234" and T.Width (Items, 1) = T.Edge);
   T.Draw (Items, 1, C, 0, 0, 0);
   pragma Assert (Pixels /= Prev);
   Prev := Pixels;
   Pixels := [others => 0];
   Publish (1, 11, "alarm", (Form => B.Symbol, Mark => '!', others => <>));
   T.Draw (Items, 1, C, 0, 0, 0);
   pragma Assert (Pixels /= Prev);
   Publish (1, 11, "level", (Form => B.Percentage, Level => 73, others => <>));
   pragma Assert (T.Description (Items, 1) = "level 73%" and T.Width (Items, 1) > T.Edge);
   Publish (1, 11, "level", (Form => B.Percentage, Known => False, Compact => B.Omit, others => <>));
   pragma Assert (T.Description (Items, 1) = "level --%" and T.Width (Items, 1) = T.Edge);
   for I in 2 .. 4 loop
      Publish (Live_Surface_Name (I), Unsigned_64 (10 + I), "graph", B.No_Badge);
   end loop;
   Publish (5, 15, "pump", Mark, Resources_Exhausted, False);
   T.Remove (Items, 2, Changed);
   pragma Assert (Changed and T.Width (Items, 2) = 0);
   Publish (5, 15, "pump", (Form => B.Dot, others => <>));
   pragma Assert (T.Window (Items, 2) = 5);
   Publish (5, 15, "", B.No_Badge);
   Publish (5, 15, "", B.No_Badge, Success, False);
   Put_Line ("PASS: taskbar codec, ownership, capacity, update, render, teardown and reuse");
end Taskbar_Tests;
