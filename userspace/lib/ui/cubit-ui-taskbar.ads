with CuBit.Desktop_Protocol;
with CuBit.CVIF.Codec;
with CuBit.UI.Icon_Badges;
with CuBit.UI.Icons;
with Interfaces;

--  The service checks the calling window and domain before publishing.
--  Clients send catalog names and badge values, never pixels or file paths.
package CuBit.UI.Taskbar is
   package DP renames CuBit.Desktop_Protocol;
   package B renames CuBit.UI.Icon_Badges;
   subtype Slot is Positive range 1 .. 4;
   Edge : constant := 24;
   type Tray is limited private;
   function Snapshot (Surface : DP.Live_Surface_Name; Name : String; Badge : B.Badge)
     return DP.Taskbar_Request with Pre => Name'Length <= DP.Taskbar_Length'Last;
   procedure Publish
     (Items : in out Tray; Item : DP.Taskbar_Request; Owner : Interfaces.Unsigned_64;
      Result : out DP.Status_Code; Changed : out Boolean);
   procedure Remove (Items : in out Tray; Surface : DP.Surface_Name; Changed : out Boolean);
   function Window (Items : Tray; Index : Slot) return DP.Surface_Name;
   function Width (Items : Tray; Index : Slot) return Natural;
   function Description (Items : Tray; Index : Slot) return String;
   procedure Draw
     (Items : in out Tray; Index : Slot; C : Canvas; X, Y : Natural; Side_Ink : Color);
private
   package Codec renames CuBit.CVIF.Codec;
   type Indicator is record
      Owner : Interfaces.Unsigned_64 := 0;
      Data : DP.Taskbar_Request;
      Mark : B.Badge := B.No_Badge;
      Cached : Codec.Pack_Icon_Count := 0;
      Icon : Icons.Icon_Object (Edge);
   end record;
   type Indicators is array (Slot) of Indicator;
   type Tray is limited record
      Pack : Codec.Pack_View := Codec.Empty_Pack;
      List : Indicators;
   end record;
end CuBit.UI.Taskbar;
