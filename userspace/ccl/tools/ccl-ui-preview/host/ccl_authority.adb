pragma Ada_2022;

--  Linux host preview backend for authority.* (CCL.Interfaces.Authority):
--  returns representative CuBit Trust Zones and 5-W Effective Authority
--  records so hosted tests and the Linux preview exercise the full CCL
--  type-checker, prelude expansion, reactive cell graph, and table views.
package body CCL_Authority is
   package A renames CCL.Interfaces.Authority;

   function Available return Boolean is (True);

   procedure Put_Str
     (Src    : String;
      Dst    : out String;
      Length : out Natural)
   is
      N : constant Natural := Natural'Min (Src'Length, Dst'Length);
   begin
      Dst := [others => ' '];
      if N > 0 then
         Dst (Dst'First .. Dst'First + N - 1) := Src (Src'First .. Src'First + N - 1);
      end if;
      Length := N;
   end Put_Str;

   procedure List_Zones
     (Entries : out A.Zone_Entry_Array;
      Count   : out Natural;
      OK      : out Boolean;
      Why     : out CuBit.Failures.Failure)
   is
      procedure Set
        (Idx       : Positive;
         Name      : String;
         Procs     : Integer_64;
         Shielded  : Boolean;
         Frozen    : Boolean;
         Network   : Boolean;
         LAN       : Boolean;
         Depth     : Integer_64)
      is
         Slot : constant Positive := Entries'First + Idx - 1;
      begin
         if Idx <= Entries'Length then
            Put_Str (Name, Entries (Slot).Name, Entries (Slot).Name_Len);
            Entries (Slot).Processes := Procs;
            Entries (Slot).Shielded := Shielded;
            Entries (Slot).Frozen := Frozen;
            Entries (Slot).Network := Network;
            Entries (Slot).LAN := LAN;
            Entries (Slot).Depth := Depth;
         end if;
      end Set;
   begin
      Entries := [others => (others => <>)];
      Set (1, "System",   18, False, False, True,  True,  0);
      Set (2, "Personal",  3, False, False, True,  True,  1);
      Set (3, "Work",      2, False, False, True,  True,  1);
      Set (4, "Web",       1, True,  False, True,  False, 1);
      Set (5, "Vault",     0, True,  False, False, False, 1);
      Count := Natural'Min (5, Entries'Length);
      OK := True;
      Why := (others => <>);
   end List_Zones;

   procedure Fill_Preview
     (PID  : Integer_64;
      Info : out A.Authority_Record)
   is
   begin
      Info := (others => <>);
      Info.PID := PID;
      if PID = 1 or else PID = 100 then
         Put_Str ("Work", Info.Zone, Info.Zone_Len);
         Put_Str ("ccl-console.app (Standard User)", Info.Who, Info.Who_Len);
         Put_Str ("Work Zone | Root: @system/domains/work", Info.Where, Info.Where_Len);
         Put_Str ("Age 42s | Password/PIN | Local Keyboard", Info.When_Active, Info.When_Active_Len);
         Put_Str ("Full + LAN (max 128)", Info.What_Network, Info.What_Network_Len);
         Put_Str ("RW @system/domains/work, RO @system/Assets", Info.What_FS, Info.What_FS_Len);
         Put_Str ("Desktop, FS, Net, Config, Secrets, Audio, Print", Info.What_Brokers, Info.What_Brokers_Len);
         Put_Str ("Manifest & Work Zone (isolated home, RO @system assets)", Info.Why, Info.Why_Len);
         Info.Shielded := False;
         Info.Frozen := False;
      else
         Put_Str ("Web", Info.Zone, Info.Zone_Len);
         Put_Str ("browser.app (Standard User)", Info.Who, Info.Who_Len);
         Put_Str ("Web Zone | Root: @system/domains/web", Info.Where, Info.Where_Len);
         Put_Str ("Age 19s | Unauthenticated | Local Keyboard", Info.When_Active, Info.When_Active_Len);
         Put_Str ("Public Web Only (no LAN, max 64)", Info.What_Network, Info.What_Network_Len);
         Put_Str ("RW @system/domains/web, RO @system/Assets", Info.What_FS, Info.What_FS_Len);
         Put_Str ("Desktop, FS, Net, Config, Audio", Info.What_Brokers, Info.What_Brokers_Len);
         Put_Str ("Manifest & Web Zone (Shielded, public net only, no LAN)", Info.Why, Info.Why_Len);
         Info.Shielded := True;
         Info.Frozen := False;
      end if;
   end Fill_Preview;

   procedure Query_Self
     (Info : out A.Authority_Record;
      OK   : out Boolean;
      Why  : out CuBit.Failures.Failure)
   is
   begin
      Fill_Preview (100, Info);
      OK := True;
      Why := (others => <>);
   end Query_Self;

   procedure Query_Pid
     (PID  : Integer_64;
      Info : out A.Authority_Record;
      OK   : out Boolean;
      Why  : out CuBit.Failures.Failure)
   is
   begin
      if PID <= 0 then
         Info := (others => <>);
         OK := False;
         Why := CuBit.Failures.Failed (CuBit.Failures.Invalid_Argument, "pid must be positive");
         return;
      end if;
      Fill_Preview (PID, Info);
      OK := True;
      Why := (others => <>);
   end Query_Pid;

   procedure Query_Zone
     (Zone_Name : String;
      Info      : out A.Authority_Record;
      OK        : out Boolean;
      Why       : out CuBit.Failures.Failure)
   is
   begin
      if Zone_Name'Length = 0 then
         Info := (others => <>);
         OK := False;
         Why := CuBit.Failures.Failed (CuBit.Failures.Invalid_Argument, "zone name required");
         return;
      end if;
      Fill_Preview ((if Zone_Name = "Web" then 2 else 100), Info);
      Put_Str (Zone_Name, Info.Zone, Info.Zone_Len);
      OK := True;
      Why := (others => <>);
   end Query_Zone;

   procedure Create_Zone
     (Spec : String; Report : out String; Length : out Natural;
      OK : out Boolean; Why : out CuBit.Failures.Failure)
   is
   begin
      Put_Str ("Created Trust Zone (preview): " & Spec, Report, Length);
      OK := Spec'Length > 0;
      Why := (if OK then (others => <>)
              else CuBit.Failures.Failed (CuBit.Failures.Invalid_Argument, "zone name required"));
   end Create_Zone;

   procedure Pause_Zone
     (Zone_Name : String; Report : out String; Length : out Natural;
      OK : out Boolean; Why : out CuBit.Failures.Failure)
   is
   begin
      Put_Str ("Paused Trust Zone """ & Zone_Name & """", Report, Length);
      OK := Zone_Name'Length > 0;
      Why := (others => <>);
   end Pause_Zone;

   procedure Resume_Zone
     (Zone_Name : String; Report : out String; Length : out Natural;
      OK : out Boolean; Why : out CuBit.Failures.Failure)
   is
   begin
      Put_Str ("Resumed Trust Zone """ & Zone_Name & """", Report, Length);
      OK := Zone_Name'Length > 0;
      Why := (others => <>);
   end Resume_Zone;

   procedure Wipe_Zone
     (Zone_Name : String; Report : out String; Length : out Natural;
      OK : out Boolean; Why : out CuBit.Failures.Failure)
   is
   begin
      Put_Str ("Wiped Trust Zone """ & Zone_Name & """", Report, Length);
      OK := Zone_Name'Length > 0;
      Why := (others => <>);
   end Wipe_Zone;

   procedure Export_CCL
     (Zone_Name : String; Report : out String; Length : out Natural;
      OK : out Boolean; Why : out CuBit.Failures.Failure)
   is
   begin
      Put_Str
        ("(setting ""trust.zone." & Zone_Name & """ (Trust_Zone label => """ & Zone_Name & """))",
         Report, Length);
      OK := Zone_Name'Length > 0;
      Why := (others => <>);
   end Export_CCL;

end CCL_Authority;
