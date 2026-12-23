--  Live CVIF states shared by the Deskbar button and its open panel.
pragma Ada_2022;
with CuBit.Audio_Control;
with CuBit.Power_Sources;
with CuBit.UI.Icon_Catalogs;

package Desktop_Status_Art is
   subtype Signal_Level is Natural range 0 .. 4;
   subtype Icon_Ref is CuBit.UI.Icon_Catalogs.Icon_Ref;

   --  A visible scan result has a signal even when it is not the joined SSID.
   function Wifi (Bars : Signal_Level; Connected : Boolean := True) return Icon_Ref;
   function Battery (Power : CuBit.Power_Sources.Summary) return Icon_Ref;
   function Volume (Level : CuBit.Audio_Control.Percent; Muted : Boolean) return Icon_Ref;
   function Camera return Icon_Ref;
   function Camera_Record return Icon_Ref;
   function Microphone return Icon_Ref;
   function Bluetooth return Icon_Ref;
   function Headphones return Icon_Ref;
   function Mouse return Icon_Ref;
   function Devices return Icon_Ref;
   function Lookup (Name : String) return Icon_Ref;

   procedure Draw (C : CuBit.UI.Canvas; X, Y : Natural; Ref : Icon_Ref);
   procedure Draw_Sized (C : CuBit.UI.Canvas; X, Y, Edge : Natural; Ref : Icon_Ref);
   procedure Draw_With_Ribbon
     (C : CuBit.UI.Canvas; X, Y : Natural; Ref : Icon_Ref; Ribbon : String);
end Desktop_Status_Art;
