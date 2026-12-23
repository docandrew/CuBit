pragma Ada_2022;
with CuBit.UI.Icon_Ribbons;
with CuBit.UI.Stock_Icons;
with Desktop_Icons;
with Desktop_Power_Text;

package body Desktop_Status_Art is
   package Stock renames CuBit.UI.Stock_Icons;
   package R     renames CuBit.UI.Icon_Ribbons;
   --  Six Wi-Fi states, five Volume states, battery states, Camera /
   --  Microphone / Media_Record, Bluetooth / Headphones / Mouse / Devices,
   --  plus up to 8 live custom Deskbar CVIF widgets.
   Cache : CuBit.UI.Icon_Catalogs.Context (28);

   function Wifi (Bars : Signal_Level; Connected : Boolean := True) return Icon_Ref is
      Signals : constant array (Signal_Level) of Icon_Ref :=
        [Stock.Wifi_0, Stock.Wifi_1, Stock.Wifi_2, Stock.Wifi_3, Stock.Wifi_4];
   begin
      return (if Connected then Signals (Bars) else Stock.Wifi_Off);
   end Wifi;

   subtype Charge_Step is Natural range 0 .. 20;
   type Indicator is (Normal, Low, Mains, Low_Mains);
   type State_Table is array (Charge_Step, Indicator) of Icon_Ref;
   --  Retain compile-time checking even if catalog entries are reordered.
   Levels : constant State_Table :=
     [
       0 => [Stock.Bat_000, Stock.Bat_000_Lo, Stock.Bat_000_Ac, Stock.Bat_000_La],
       1 => [Stock.Bat_005, Stock.Bat_005_Lo, Stock.Bat_005_Ac, Stock.Bat_005_La],
       2 => [Stock.Bat_010, Stock.Bat_010_Lo, Stock.Bat_010_Ac, Stock.Bat_010_La],
       3 => [Stock.Bat_015, Stock.Bat_015_Lo, Stock.Bat_015_Ac, Stock.Bat_015_La],
       4 => [Stock.Bat_020, Stock.Bat_020_Lo, Stock.Bat_020_Ac, Stock.Bat_020_La],
       5 => [Stock.Bat_025, Stock.Bat_025_Lo, Stock.Bat_025_Ac, Stock.Bat_025_La],
       6 => [Stock.Bat_030, Stock.Bat_030_Lo, Stock.Bat_030_Ac, Stock.Bat_030_La],
       7 => [Stock.Bat_035, Stock.Bat_035_Lo, Stock.Bat_035_Ac, Stock.Bat_035_La],
       8 => [Stock.Bat_040, Stock.Bat_040_Lo, Stock.Bat_040_Ac, Stock.Bat_040_La],
       9 => [Stock.Bat_045, Stock.Bat_045_Lo, Stock.Bat_045_Ac, Stock.Bat_045_La],
      10 => [Stock.Bat_050, Stock.Bat_050_Lo, Stock.Bat_050_Ac, Stock.Bat_050_La],
      11 => [Stock.Bat_055, Stock.Bat_055_Lo, Stock.Bat_055_Ac, Stock.Bat_055_La],
      12 => [Stock.Bat_060, Stock.Bat_060_Lo, Stock.Bat_060_Ac, Stock.Bat_060_La],
      13 => [Stock.Bat_065, Stock.Bat_065_Lo, Stock.Bat_065_Ac, Stock.Bat_065_La],
      14 => [Stock.Bat_070, Stock.Bat_070_Lo, Stock.Bat_070_Ac, Stock.Bat_070_La],
      15 => [Stock.Bat_075, Stock.Bat_075_Lo, Stock.Bat_075_Ac, Stock.Bat_075_La],
      16 => [Stock.Bat_080, Stock.Bat_080_Lo, Stock.Bat_080_Ac, Stock.Bat_080_La],
      17 => [Stock.Bat_085, Stock.Bat_085_Lo, Stock.Bat_085_Ac, Stock.Bat_085_La],
      18 => [Stock.Bat_090, Stock.Bat_090_Lo, Stock.Bat_090_Ac, Stock.Bat_090_La],
      19 => [Stock.Bat_095, Stock.Bat_095_Lo, Stock.Bat_095_Ac, Stock.Bat_095_La],
      20 => [Stock.Battery, Stock.Bat_100_Lo, Stock.Bat_100_Ac, Stock.Bat_100_La]];

   function Battery (Power : CuBit.Power_Sources.Summary) return Icon_Ref is
      Low_Flag : constant Boolean := Desktop_Power_Text.Low_Mark (Power);
      AC : constant Boolean := Desktop_Power_Text.Mains_Mark (Power);
      Mark : constant Indicator :=
        (if AC then (if Low_Flag then Low_Mains else Mains)
         elsif Low_Flag then Low else Normal);
      Value : constant Natural := Natural (Power.Charge.Value);
      Whole : constant := CuBit.Power_Sources.Whole;
      Step : constant := Whole / Charge_Step'Last;
   begin
      if not Power.Charge.Known then
         return (if AC then Stock.Bat_Unk_Ac elsif Low_Flag then Stock.Bat_Unk_Lo else Stock.Bat_Unk);
      end if;
      --  Reserve empty and full for exact endpoints. The badge stays exact.
      return Levels
        ((if Value = 0 then 0 elsif Value = Whole then Charge_Step'Last
          else Natural'Max (1, Natural'Min (Charge_Step'Last - 1, (Value + Step / 2) / Step))), Mark);
   end Battery;

   function Volume (Level : CuBit.Audio_Control.Percent; Muted : Boolean) return Icon_Ref is
   begin
      if Muted then
         return Stock.Volume_Muted;
      elsif Level = 0 then
         return Stock.Volume_Zero;
      elsif Level <= 33 then
         return Stock.Volume_Low;
      elsif Level <= 66 then
         return Stock.Volume;
      else
         return Stock.Volume_High;
      end if;
   end Volume;

   function Camera return Icon_Ref is (Stock.Video);
   function Camera_Record return Icon_Ref is (Stock.Media_Record);
   function Microphone return Icon_Ref is (Stock.Microphone);
   function Bluetooth return Icon_Ref is (Stock.Bt_Connected);
   function Headphones return Icon_Ref is (Stock.Headphones);
   function Mouse return Icon_Ref is (Stock.Mouse);
   function Devices return Icon_Ref is (Stock.Devices);
   function Lookup (Name : String) return Icon_Ref is
     (CuBit.UI.Icon_Catalogs.Lookup (Cache, Name));

   procedure Draw (C : CuBit.UI.Canvas; X, Y : Natural; Ref : Icon_Ref) is
      Size : constant := Desktop_Icons.ICON_SIZE;
   begin
      CuBit.UI.Icon_Catalogs.Draw (Cache, C, (X, Y, Size, Size), Ref);
   end Draw;

   procedure Draw_Sized (C : CuBit.UI.Canvas; X, Y, Edge : Natural; Ref : Icon_Ref) is
   begin
      CuBit.UI.Icon_Catalogs.Draw (Cache, C, (X, Y, Edge, Edge), Ref);
   end Draw_Sized;

   procedure Draw_With_Ribbon
     (C : CuBit.UI.Canvas; X, Y : Natural; Ref : Icon_Ref; Ribbon : String)
   is
      Size : constant := Desktop_Icons.ICON_SIZE;
   begin
      if Ribbon'Length > 0 and then R.Valid (Ribbon) then
         CuBit.UI.Icon_Catalogs.Draw
           (Cache, C, (X, Y, Size, Size), Ref, Ribbon => R.Make (Ribbon));
      else
         CuBit.UI.Icon_Catalogs.Draw (Cache, C, (X, Y, Size, Size), Ref);
      end if;
   end Draw_With_Ribbon;
end Desktop_Status_Art;
