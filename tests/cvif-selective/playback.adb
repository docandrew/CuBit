with Ada.Command_Line;
with Ada.Real_Time; use Ada.Real_Time;
with Ada.Text_IO;
with CuBit.UI; use CuBit.UI;
with CuBit.UI.Icon_Catalogs;
with CuBit.UI.Stock_Icons;
with Transport;
procedure Playback is
   package Art renames CuBit.UI.Icon_Catalogs;
   package Stock renames CuBit.UI.Stock_Icons;
   use type Art.Icon_Ref;
   use type Color;
   Ctx : Art.Context (6);
   Pixels : aliased array (0 .. 6 * 32 * 32 - 1) of Color := [others => 0];
   Canvas_1x : constant Canvas := (addr => Pixels'Address, width => 192,
     height => 32, pitch => 192 * 4, others => <>);
   Symbols : constant array (0 .. 5) of Art.Icon_Ref :=
     [Stock.Media_Prev, Stock.Media_Play, Stock.Media_Pause, Stock.Media_Stop,
      Stock.Media_Next, Transport.Record_Button];
   Names : constant array (0 .. 5) of String (1 .. 12) :=
     ["media-prev  ", "media-play  ", "media-pause ", "media-stop  ",
      "media-next  ", "media-record"];

   procedure Paint is
   begin
      Pixels := [others => 0];
      for J in Symbols'Range loop
         Art.Draw (Ctx, Canvas_1x, (32 * J, 0, 32, 32), Symbols (J));
      end loop;
   end Paint;

   Start : Time;
   Cold, Warm : Time_Span;
   Frames : constant := 10_000;
begin
   Start := Clock;
   Paint;
   Cold := Clock - Start;
   pragma Assert (Art.Decode_Count (Ctx) = 6);
   Start := Clock;
   for Pass in 1 .. Frames loop Paint; end loop;
   Warm := Clock - Start;
   pragma Assert (Art.Decode_Count (Ctx) = 6);
   Ada.Text_IO.Put_Line (Ada.Text_IO.Standard_Error,
     "Six icons, first paint (s)" & To_Duration (Cold)'Image &
     " mean cached paint (s)" & To_Duration (Warm / Frames)'Image);

   for J in Symbols'Range loop
      declare
         Last : Natural := Names (J)'Last;
      begin
         while Names (J) (Last) = ' ' loop Last := Last - 1; end loop;
         pragma Assert (Art.Lookup (Ctx, Names (J) (1 .. Last)) = Symbols (J));
         pragma Assert (for some K in 0 .. 1023 =>
           Pixels ((K / 32) * 192 + 32 * J + (K mod 32)) /= 0);
      end;
   end loop;
   --  A name supplied only at runtime should resolve only when included.
   pragma Assert ((Art.Lookup (Ctx, Ada.Command_Line.Argument (1)) /= Art.No_Icon)
                  = Boolean'Value (Ada.Command_Line.Argument (2)));
   for Pixel of Pixels loop
      Ada.Text_IO.Put_Line (Pixel'Image);
   end loop;
end Playback;
