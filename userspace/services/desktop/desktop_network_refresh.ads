------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  The Deskbar's network items talking to wifi.svc and netmgr (UI-027),
--  never waiting on either: commands run on Desktop_Async_Worker Lane 1 and
--  watches run on Desktop_Async_Worker Lane 2 signaling Badge_Async_Worker
--  (16#0100#).
------------------------------------------------------------------------------
with Interfaces;
with CuBit.Wifi_Control;
with CuBit.Wifi_Report;
with CuBit.Net_Manager_Report;
with CuBit.UI.Editor;
with Desktop_Async_Worker;

package Desktop_Network_Refresh is
   use type Interfaces.Unsigned_64;
   package C renames CuBit.Wifi_Control;
   Worker_Wake_Badge : constant Interfaces.Unsigned_64 :=
     Desktop_Async_Worker.Worker_Wake_Badge;

   function Wifi_Granted return Boolean;
   function Net_Granted return Boolean;

   procedure Start (Now : Interfaces.Unsigned_64; Sequence : in out Interfaces.Unsigned_64);

   function Has_Ready return Boolean;

   procedure Take_Wifi (Report : out CuBit.Wifi_Report.Report; Have, Fresh : out Boolean);
   procedure Take_Net (Report : out CuBit.Net_Manager_Report.Report; Have, Fresh : out Boolean);

   ---------------------------------------------------------------------------
   --  Wi-Fi commands (one in flight, Lane 1).
   ---------------------------------------------------------------------------
   type Wifi_Command is (None, Store_Passphrase, Join, Forget, Refresh);
   function Wifi_Free return Boolean;

   procedure Store_Passphrase (Name : C.SSID; Field : in out CuBit.UI.Editor.Edit_State;
                               Sequence : in out Interfaces.Unsigned_64)
   with Post => CuBit.UI.Editor.Length (Field) = 0;
   procedure Join (Name : C.SSID; Sequence : in out Interfaces.Unsigned_64);
   procedure Forget (Name : C.SSID; Sequence : in out Interfaces.Unsigned_64);
   procedure Refresh (Sequence : in out Interfaces.Unsigned_64);

   type Wifi_Result is record
      Done      : Wifi_Command := None;
      Delivered : Boolean := False;
      OK        : Boolean := False;
      Why_Not   : C.Refusal := C.Malformed;
   end record;
   procedure Take_Wifi_Result (Result : out Wifi_Result);

   ---------------------------------------------------------------------------
   --  netmgr commands (one in flight, Lane 1).
   ---------------------------------------------------------------------------
   function Net_Free return Boolean;

   procedure Apply (Name, Source : String; DNS_Changed : Boolean;
                    DNS_1, DNS_2 : Interfaces.Unsigned_32;
                    Sequence : in out Interfaces.Unsigned_64)
   with Pre => Name'Length in 1 .. 16 and then Source'Length in 1 .. 1_024;

   type Net_Result is record
      Fresh     : Boolean := False;
      Delivered : Boolean := False;
      OK        : Boolean := False;
   end record;
   procedure Take_Net_Result (Result : out Net_Result);

   procedure Stop;
end Desktop_Network_Refresh;
