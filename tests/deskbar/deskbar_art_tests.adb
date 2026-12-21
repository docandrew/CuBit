pragma Ada_2022;
with Ada.Text_IO;
with CuBit.UI; use CuBit.UI;
with CuBit.UI.Icon_Catalogs;
with CuBit.UI.Stock_Icons;
with CuBit.Power_Sources;
with Desktop_Status_Art;

procedure Deskbar_Art_Tests is
   package Art renames Desktop_Status_Art;
   package Cat renames CuBit.UI.Icon_Catalogs;
   package PS renames CuBit.Power_Sources;
   package Stock renames CuBit.UI.Stock_Icons;
   use type Cat.Icon_Ref, Color;
   Power : PS.Summary;
   Pixels : aliased array (0 .. 31 * 32 - 1) of Color;
   C : constant Canvas := (addr => Pixels'Address, width => 31, height => 32, pitch => 31*4, others => <>);
   Ctx : Cat.Context (1);

   procedure Check (Item : Cat.Icon_Ref; Name : String) is
      Painted : Boolean := False;
      Background : constant Color := 16#F4F7FC#;
   begin
      pragma Assert (Item /= Cat.No_Icon and then Cat.Lookup (Ctx, Name) = Item, Name);
      Pixels := [others => Background];
      Art.Draw (C, 3, 4, Item);
      for I in Pixels'Range loop
         if Pixels (I) /= Background then
            pragma Assert (I mod 31 in 3 .. 26 and then I / 31 in 4 .. 27);
            Painted := True;
         end if;
      end loop;
      pragma Assert (Painted, Name);
   end Check;

   function Digit (Value : Natural) return Character is (Character'Val (48 + Value mod 10));
begin
   Check (Art.Wifi (4, Connected => False), "wifi-off");
   for Bars in Art.Signal_Level loop
      Check (Art.Wifi (Bars), "wifi-" & Digit (Bars));
   end loop;
   for Low in Boolean loop
      Power.Low := (if Low then PS.Set else PS.Clear);
      for AC in Boolean loop
         Power.Runs_On := (if AC then PS.Mains else PS.Battery);
         Power.Charge := PS.Unknown_Per_Mille;
         Check (Art.Battery (Power), (if AC then "bat-unk-ac" elsif Low then "bat-unk-lo" else "bat-unk"));
         for I in 0 .. 20 loop
            Power.Charge := (True, PS.Per_Mille_Value (I * 50));
            declare
               Level : constant String := [Digit (I / 20), Digit (I / 2), Digit (I * 5)];
               Suffix : constant String :=
                 (if Low and AC then "-la" elsif Low then "-lo" elsif AC then "-ac" else "");
            begin
               Check (Art.Battery (Power),
                      (if I = 20 and Suffix = "" then "battery" else "bat-" & Level & Suffix));
            end;
         end loop;
      end loop;
   end loop;
   Power := (Charge => (True, 1), others => <>);
   pragma Assert (Art.Battery (Power) = Stock.Bat_005);
   Power.Charge.Value := 724;
   pragma Assert (Art.Battery (Power) = Stock.Bat_070);
   Power.Charge.Value := 725;
   pragma Assert (Art.Battery (Power) = Stock.Bat_075);
   Power.Charge.Value := 999;
   pragma Assert (Art.Battery (Power) = Stock.Bat_095);
   Power.State := PS.Charging;
   pragma Assert (Art.Battery (Power) = Stock.Bat_095_Ac);
   --  The same status button and panel painter run on a density-aware
   --  Desktop_Layer. Compare the full frame, including untouched margins.
   declare
      type Frame is array (0 .. 124 * 64 - 1) of Color;
      Actual, Expected : aliased Frame := [others => 16#1B2732#];
      Scaled : constant Canvas := (addr => Actual'Address, width => 62, height => 32,
        pitch => 124 * 4, densityNumerator => 2, others => <>);
      Native : constant Canvas := (addr => Expected'Address, width => 124, height => 64,
        pitch => 124 * 4, others => <>);
   begin
      Art.Draw (Scaled, 3, 4, Art.Wifi (3));
      Art.Draw (Scaled, 34, 4, Art.Battery (Power));
      Cat.Draw (Ctx, Native, (6, 8, 48, 48), Stock.Wifi_3);
      Cat.Draw (Ctx, Native, (68, 8, 48, 48), Stock.Bat_095_Ac);
      pragma Assert (Actual = Expected);
   end;
   Ada.Text_IO.Put_Line ("PASS Deskbar Wi-Fi, charge states, rounding and 1x/2x paint bounds");
end Deskbar_Art_Tests;
