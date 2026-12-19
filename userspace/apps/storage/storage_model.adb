------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  State model implementation for Storage, Snapshots & Storehouse Manager
--  (storage.app, APP-010.12).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces;
with Storehouse.Profiles;

package body Storage_Model is
   package SS  renames System_Snapshots;
   package SSD renames System_Snapshots.Diff;
   package SP  renames Storehouse.Profiles;
   use type Interfaces.Unsigned_8;
   use type Interfaces.Unsigned_32;
   use type Interfaces.Unsigned_64;

   function Trim_Nat (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      return S (S'First + 1 .. S'Last);
   end Trim_Nat;

   function To_Lower (C : Character) return Character is
     (if C in 'A' .. 'Z' then Character'Val (Character'Pos (C) + 32) else C);

   function Contains_CI (Haystack, Needle : String) return Boolean is
   begin
      if Needle'Length = 0 then return True; end if;
      if Needle'Length > Haystack'Length then return False; end if;
      for I in Haystack'First .. Haystack'Last - Needle'Length + 1 loop
         declare
            Ok : Boolean := True;
         begin
            for J in 0 .. Needle'Length - 1 loop
               if To_Lower (Haystack (I + J)) /= To_Lower (Needle (Needle'First + J)) then
                  Ok := False;
                  exit;
               end if;
            end loop;
            if Ok then return True; end if;
         end;
      end loop;
      return False;
   end Contains_CI;

   procedure Set_Status (M : in out Storage_State; Msg : String) is
      L : constant Natural := Natural'Min (Msg'Length, M.Status_Text'Length);
   begin
      M.Status_Text := [others => ' '];
      if L > 0 then
         M.Status_Text (1 .. L) := Msg (Msg'First .. Msg'First + L - 1);
      end if;
      M.Status_Len := L;
   end Set_Status;

   function Status_Str (M : Storage_State) return String is
     (if M.Status_Len = 0 then "" else M.Status_Text (1 .. M.Status_Len));

   function Dir_Label (D : Dir_Node) return String is
     (if D.Label_Len = 0 then "" else D.Label (1 .. D.Label_Len));

   function Pkg_Name (P : Storehouse_Pkg) return String is
     (if P.Name_Len = 0 then "" else P.Name (1 .. P.Name_Len));

   function Pkg_Profile (P : Storehouse_Pkg) return String is
     (if P.Profile_Len = 0 then "" else P.Profile (1 .. P.Profile_Len));

   function Pkg_Suite (P : Storehouse_Pkg) return String is
     (if P.Suite_Len = 0 then "" else P.Suite (1 .. P.Suite_Len));

   function Pkg_Kind_Label (K : Pkg_Kind) return String is
     (case K is
         when Kind_Service   => "Service",
         when Kind_App       => "App",
         when Kind_Library   => "Library",
         when Kind_Toolchain => "Toolchain");

   function Pkg_GC_Label (S : Pkg_GC_State) return String is
     (case S is
         when GC_Active_Pin   => "Active Pin",
         when GC_Snapshot_Ref => "Snapshot Ref",
         when GC_Unreferenced => "Unreferenced");

   function Short_Digest (D : SS.Digest) return String is
      H : constant String := SS.Hex (D);
   begin
      return H (1 .. 10);
   end Short_Digest;

   function Format_MB_GB (MB : Natural) return String is
   begin
      if MB = 0 then
         return "0 MB";
      elsif MB < 1024 then
         return Trim_Nat (MB) & " MB";
      else
         declare
            Tenths : constant Natural := (MB * 10) / 1024;
         begin
            return Trim_Nat (Tenths / 10) & "." & Trim_Nat (Tenths mod 10) & " GB";
         end;
      end if;
   end Format_MB_GB;

   function Format_Share_Pct (Part_MB, Total_MB : Natural) return String is
   begin
      if Total_MB = 0 then
         return "0.0%";
      end if;
      declare
         Tenths : constant Natural :=
           Natural ((Interfaces.Unsigned_64 (Part_MB) * 1000) / Interfaces.Unsigned_64 (Total_MB));
      begin
         return Trim_Nat (Tenths / 10) & "." & Trim_Nat (Tenths mod 10) & "%";
      end;
   end Format_Share_Pct;

   function Format_Count (N : Natural) return String is
      Raw : constant String := Trim_Nat (N);
   begin
      if Raw'Length <= 3 then
         return Raw;
      else
         return Raw (Raw'First .. Raw'Last - 3) & "," & Raw (Raw'Last - 2 .. Raw'Last);
      end if;
   end Format_Count;

   function Make_Digest (Seed : Interfaces.Unsigned_8) return SS.Digest is
      D : SS.Digest := SS.Zero_Digest;
   begin
      for I in SS.Digest_Index loop
         D (I) := Seed xor Interfaces.Unsigned_8 ((I * 37 + Natural (Seed) * 13) mod 256);
      end loop;
      return D;
   end Make_Digest;

   ----------------------------------------------------------------------------
   --  Volume Accounting
   ----------------------------------------------------------------------------
   function Reclaimable_MB (M : Storage_State) return Natural is
      Sum : Natural := 0;
   begin
      for I in 1 .. M.Pkg_Total loop
         if M.Pkgs (I).Active and then M.Pkgs (I).GC_State = GC_Unreferenced then
            Sum := Sum + M.Pkgs (I).Size_MB;
         end if;
      end loop;
      return Sum;
   end Reclaimable_MB;

   function Reclaimable_Count (M : Storage_State) return Natural is
      Cnt : Natural := 0;
   begin
      for I in 1 .. M.Pkg_Total loop
         if M.Pkgs (I).Active and then M.Pkgs (I).GC_State = GC_Unreferenced then
            Cnt := Cnt + 1;
         end if;
      end loop;
      return Cnt;
   end Reclaimable_Count;

   function Pinned_Pkg_Count (M : Storage_State) return Natural is
      Cnt : Natural := 0;
   begin
      for I in 1 .. M.Pkg_Total loop
         if M.Pkgs (I).Active and then M.Pkgs (I).GC_State /= GC_Unreferenced then
            Cnt := Cnt + 1;
         end if;
      end loop;
      return Cnt;
   end Pinned_Pkg_Count;

   function Storehouse_Used_MB (M : Storage_State) return Natural is
      Sum : Natural := 0;
   begin
      for I in 1 .. M.Dir_Total loop
         if M.Dirs (I).Active and then M.Dirs (I).Depth = 0
           and then M.Dirs (I).Category = Cat_Storehouse
         then
            Sum := Sum + M.Dirs (I).Size_MB;
         end if;
      end loop;
      return Sum;
   end Storehouse_Used_MB;

   function Snapshots_Used_MB (M : Storage_State) return Natural is
      Sum : Natural := 0;
   begin
      for I in 1 .. M.Dir_Total loop
         if M.Dirs (I).Active and then M.Dirs (I).Depth = 0
           and then M.Dirs (I).Category = Cat_Snapshots
         then
            Sum := Sum + M.Dirs (I).Size_MB;
         end if;
      end loop;
      return Sum;
   end Snapshots_Used_MB;

   function User_Zone_Used_MB (M : Storage_State) return Natural is
      Sum : Natural := 0;
   begin
      for I in 1 .. M.Dir_Total loop
         if M.Dirs (I).Active and then M.Dirs (I).Depth = 0
           and then M.Dirs (I).Category = Cat_User_Zone
         then
            Sum := Sum + M.Dirs (I).Size_MB;
         end if;
      end loop;
      return Sum;
   end User_Zone_Used_MB;

   function Apps_Cache_Used_MB (M : Storage_State) return Natural is
      Sum : Natural := 0;
   begin
      for I in 1 .. M.Dir_Total loop
         if M.Dirs (I).Active and then M.Dirs (I).Depth = 0
           and then M.Dirs (I).Category = Cat_Apps_Cache
         then
            Sum := Sum + M.Dirs (I).Size_MB;
         end if;
      end loop;
      return Sum;
   end Apps_Cache_Used_MB;

   function Total_Used_MB (M : Storage_State) return Natural is
     (Storehouse_Used_MB (M) + Snapshots_Used_MB (M)
      + User_Zone_Used_MB (M) + Apps_Cache_Used_MB (M));

   function Free_MB (M : Storage_State) return Natural is
      U : constant Natural := Total_Used_MB (M);
   begin
      return (if M.Total_MB > U then M.Total_MB - U else 0);
   end Free_MB;

   procedure Sync_Directory_Totals (M : in out Storage_State) is
      GC_MB  : constant Natural := Reclaimable_MB (M);
      GC_Cnt : constant Natural := Reclaimable_Count (M);
      Pin_MB : Natural := 0;
      Pin_N  : Natural := 0;
   begin
      for I in 1 .. M.Pkg_Total loop
         if M.Pkgs (I).Active and then M.Pkgs (I).GC_State /= GC_Unreferenced then
            Pin_MB := Pin_MB + M.Pkgs (I).Size_MB;
            Pin_N := Pin_N + 1;
         end if;
      end loop;

      --  Keep Storehouse directory tree rows synced with live Storehouse package & GC state
      for I in 1 .. M.Dir_Total loop
         if M.Dirs (I).Active then
            if M.Dirs (I).Category = Cat_Reclaimable then
               M.Dirs (I).Size_MB := GC_MB;
               M.Dirs (I).Items := GC_Cnt;
            elsif Dir_Label (M.Dirs (I)) = "executables/ (pinned)" then
               M.Dirs (I).Size_MB := Pin_MB;
               M.Dirs (I).Items := Pin_N;
            elsif M.Dirs (I).Category = Cat_Snapshots and then M.Dirs (I).Depth = 0 then
               M.Dirs (I).Size_MB := M.Snap_Total * 3_168;
               M.Dirs (I).Items := M.Snap_Total;
            end if;
         end if;
      end loop;

      --  Roll up depth-0 folder sums from their depth-1 children
      for I in 1 .. M.Dir_Total loop
         if M.Dirs (I).Active and then M.Dirs (I).Depth = 0 and then M.Dirs (I).Expandable then
            declare
               Sum_MB : Natural := 0;
               Sum_It : Natural := 0;
               J      : Natural := I + 1;
            begin
               while J <= M.Dir_Total and then M.Dirs (J).Depth > 0 loop
                  Sum_MB := Sum_MB + M.Dirs (J).Size_MB;
                  Sum_It := Sum_It + M.Dirs (J).Items;
                  J := J + 1;
               end loop;
               M.Dirs (I).Size_MB := Sum_MB;
               M.Dirs (I).Items := Sum_It;
            end;
         end if;
      end loop;
   end Sync_Directory_Totals;

   ----------------------------------------------------------------------------
   --  Seeding Realistic CuBit System Storage, Snapshots & Storehouse State
   ----------------------------------------------------------------------------
   procedure Seed_Dirs (M : in out Storage_State; Vol : Positive) is
      procedure Add
        (D : Natural; Exp : Boolean; Cat : Dir_Category; Lbl : String; MB, Items : Natural)
      is
         L : constant Natural := Natural'Min (Lbl'Length, MAX_LABEL);
      begin
         M.Dir_Total := M.Dir_Total + 1;
         declare
            N : Dir_Node renames M.Dirs (M.Dir_Total);
         begin
            N.Active := True;
            N.Depth := D;
            N.Expandable := Exp;
            N.Expanded := True;
            N.Category := Cat;
            N.Label := [others => ' '];
            N.Label (1 .. L) := Lbl (Lbl'First .. Lbl'First + L - 1);
            N.Label_Len := L;
            N.Size_MB := MB;
            N.Items := Items;
         end;
      end Add;
   begin
      M.Dir_Total := 0;
      if Vol = 1 then
         M.Total_MB := 262_144; -- 256 GB NVMe0
         M.Temp_C := 34;
         Add (0, True,  Cat_Storehouse,  "@system/storehouse/",     43_827, 1_420);
         Add (1, False, Cat_Storehouse,  "executables/ (pinned)",   18_842,    12);
         Add (1, False, Cat_Reclaimable, "unreferenced (GC-able)",   6_349,     4);
         Add (1, False, Cat_Storehouse,  "toolchains/ (GNAT+Rust)", 18_636, 1_353);
         Add (0, True,  Cat_User_Zone,   "@home/",                  45_260, 8_912);
         Add (1, False, Cat_User_Zone,   "Recordings/",             16_794,    42);
         Add (1, False, Cat_User_Zone,   "Photos/",                 20_275, 3_120);
         Add (1, False, Cat_User_Zone,   "Downloads/",               8_191,   114);
         Add (0, False, Cat_Snapshots,   "@system/snapshots/",      19_008,     6);
         Add (0, False, Cat_Apps_Cache,  "@system/cache/",          13_107,   418);
      else
         M.Total_MB := 1_048_576; -- 1.0 TB NVMe1 Media Scratch
         M.Temp_C := 31;
         Add (0, True,  Cat_User_Zone,   "@media/Audiobooks/",     142_336,   128);
         Add (1, False, Cat_User_Zone,   "Winter-Chronicles-WAV/",  84_992,    48);
         Add (1, False, Cat_User_Zone,   "Masters-FLAC/",           57_344,    80);
         Add (0, True,  Cat_User_Zone,   "@media/Video-Archive/",  215_040,    64);
         Add (1, False, Cat_User_Zone,   "4K-Captures/",           168_960,    24);
         Add (1, False, Cat_User_Zone,   "Clips/",                  46_080,    40);
         Add (0, False, Cat_Apps_Cache,  "@media/Render-Scratch/",  28_672,   210);
      end if;
      M.Selected_Dir := 5;
      if M.Selected_Dir > M.Dir_Total then
         M.Selected_Dir := 1;
      end if;
      if Vol = 1 then
         Sync_Directory_Totals (M);
      end if;
   end Seed_Dirs;

   procedure Seed_Storehouse_Packages (M : in out Storage_State) is
      procedure Add
        (Nm, Prof : String; Gen : Positive; K : Pkg_Kind;
         Seed : Interfaces.Unsigned_8; MB : Natural; GC : Pkg_GC_State; Suite : String)
      is
         NL : constant Natural := Natural'Min (Nm'Length, 48);
         PL : constant Natural := Natural'Min (Prof'Length, 24);
         SL : constant Natural := Natural'Min (Suite'Length, 40);
      begin
         pragma Assert (SP.Is_Profile_Name (Prof));
         M.Pkg_Total := M.Pkg_Total + 1;
         declare
            P : Storehouse_Pkg renames M.Pkgs (M.Pkg_Total);
         begin
            P.Active := True;
            P.Name := [others => ' '];
            P.Name (1 .. NL) := Nm (Nm'First .. Nm'First + NL - 1);
            P.Name_Len := NL;
            P.Profile := [others => ' '];
            P.Profile (1 .. PL) := Prof (Prof'First .. Prof'First + PL - 1);
            P.Profile_Len := PL;
            P.Generation := Gen;
            P.Kind := K;
            P.Digest := Make_Digest (Seed);
            P.Size_MB := MB;
            P.GC_State := GC;
            P.Signed_OK := True;
            P.Suite := [others => ' '];
            P.Suite (1 .. SL) := Suite (Suite'First .. Suite'First + SL - 1);
            P.Suite_Len := SL;
         end;
      end Add;
      S384 : constant String := "SIGN-001 ECDSA-P384+SHA384";
   begin
      M.Pkg_Total := 0;
      Add ("desktop.svc",        "desktop",   6, Kind_Service,   16#A1#, 2_140, GC_Active_Pin,   S384);
      Add ("snapshots.svc",      "system",    6, Kind_Service,   16#A2#, 1_420, GC_Active_Pin,   S384);
      Add ("secrets.svc",        "system",    6, Kind_Service,   16#A3#, 1_680, GC_Active_Pin,   S384);
      Add ("mixer.svc",          "system",    6, Kind_Service,   16#A4#, 1_240, GC_Active_Pin,   S384);
      Add ("music.app",          "user-apps", 6, Kind_App,       16#B1#, 2_480, GC_Active_Pin,   S384);
      Add ("audio-mixer.app",    "user-apps", 6, Kind_App,       16#B2#, 2_310, GC_Active_Pin,   S384);
      Add ("archives.app",       "user-apps", 6, Kind_App,       16#B3#, 1_960, GC_Active_Pin,   S384);
      Add ("photos.app",         "user-apps", 5, Kind_App,       16#B4#, 2_620, GC_Active_Pin,   S384);
      Add ("cubit-ui-toolkit",   "desktop",   6, Kind_Library,   16#C1#, 1_890, GC_Active_Pin,   S384);
      Add ("desktop.svc (gen 4)","desktop",   4, Kind_Service,   16#D1#, 1_102, GC_Snapshot_Ref, S384);
      --  Unreferenced / GC-able old build generations (total = 6,349 MB = 6.2 GB!)
      Add ("gnat-stage1-old",    "system",    2, Kind_Toolchain, 16#E1#, 2_410, GC_Unreferenced, S384);
      Add ("music.app (draft)",  "user-apps", 3, Kind_App,       16#E2#, 1_480, GC_Unreferenced, S384);
      Add ("photos.app (v0.1)",  "user-apps", 2, Kind_App,       16#E3#, 1_319, GC_Unreferenced, S384);
      Add ("ui-fonts-cache-old", "desktop",   1, Kind_Library,   16#E4#, 1_140, GC_Unreferenced, S384);
      M.Selected_Pkg := 1;
   end Seed_Storehouse_Packages;

   procedure Seed_Snapshots (M : in out Storage_State) is
      Ok : Boolean;
      procedure Make_Snap
        (Idx : Snap_Index; Num, Prev : SS.Snapshot_Number;
         TS : Interfaces.Unsigned_64; Lbl : String; Orig : SS.Snapshot_Origin; Star : Boolean)
      is
         S : SS.Snapshot_Value renames M.Snaps (Idx);
      begin
         S := (others => <>);
         S.Number := Num;
         S.Previous := Prev;
         S.Created_At := TS;
         SS.Set_Label (S, Lbl);
         S.Origin := Orig;
         S.Starred := Star;
         S.Has_Config_DB := True;
         S.Config_DB := Make_Digest (Interfaces.Unsigned_8 (Num + 16#40#));
         S.Has_Secrets_Vault := True;
         S.Secrets_Vault := Make_Digest (Interfaces.Unsigned_8 (Num + 16#80#));
      end Make_Snap;
   begin
      M.Snap_Total := 6;
      --  #1 Base Image
      Make_Snap (1, 1, 0, 1_765_400_000, "Base CuBit OS Image", SS.Image, True);
      SS.Put_Pin (M.Snaps (1), "desktop.svc",   Make_Digest (16#11#), Ok);
      SS.Put_Pin (M.Snaps (1), "secrets.svc",   Make_Digest (16#A3#), Ok);
      SS.Put_Setting (M.Snaps (1), "ui.theme", "Alloy", Ok);
      SS.Put_Setting (M.Snaps (1), "signing.suite", "ECDSA-P384-SHA384", Ok);

      --  #2 Tier 1 Productivity Apps
      Make_Snap (2, 2, 1, 1_765_550_000, "Tier 1: Clock, Notes, Weather, Calendar", SS.Local_Build, False);
      M.Snaps (2).Pins := M.Snaps (1).Pins;
      M.Snaps (2).Count := M.Snaps (1).Count;
      M.Snaps (2).Settings := M.Snaps (1).Settings;
      M.Snaps (2).Setting_Total := M.Snaps (1).Setting_Total;
      SS.Put_Pin (M.Snaps (2), "clock.app",    Make_Digest (16#21#), Ok);
      SS.Put_Pin (M.Snaps (2), "calendar.app", Make_Digest (16#22#), Ok);

      --  #3 Global Snip & Screenshot
      Make_Snap (3, 3, 2, 1_765_650_000, "Screenshot & Deskbar Snip Triggers", SS.Local_Build, False);
      M.Snaps (3).Pins := M.Snaps (2).Pins;
      M.Snaps (3).Count := M.Snaps (2).Count;
      M.Snaps (3).Settings := M.Snaps (2).Settings;
      M.Snaps (3).Setting_Total := M.Snaps (2).Setting_Total;
      SS.Put_Pin (M.Snaps (3), "desktop.svc",    Make_Digest (16#31#), Ok);
      SS.Put_Pin (M.Snaps (3), "screenshot.app", Make_Digest (16#32#), Ok);

      --  #4 Photos & Image Codecs
      Make_Snap (4, 4, 3, 1_765_740_000, "Photos Viewer + EXIF/JPEG/PNG Codecs", SS.Local_Build, True);
      M.Snaps (4).Pins := M.Snaps (3).Pins;
      M.Snaps (4).Count := M.Snaps (3).Count;
      M.Snaps (4).Settings := M.Snaps (3).Settings;
      M.Snaps (4).Setting_Total := M.Snaps (3).Setting_Total;
      SS.Put_Pin (M.Snaps (4), "desktop.svc", Make_Digest (16#D1#), Ok);
      SS.Put_Pin (M.Snaps (4), "photos.app",  Make_Digest (16#B4#), Ok);

      --  #5 CuBit Amp Music Player
      Make_Snap (5, 5, 4, 1_765_830_000, "CuBit Amp + Vertical_Slider Widget", SS.Local_Build, False);
      M.Snaps (5).Pins := M.Snaps (4).Pins;
      M.Snaps (5).Count := M.Snaps (4).Count;
      M.Snaps (5).Settings := M.Snaps (4).Settings;
      M.Snaps (5).Setting_Total := M.Snaps (4).Setting_Total;
      SS.Put_Pin (M.Snaps (5), "mixer.svc", Make_Digest (16#A4#), Ok);
      SS.Put_Pin (M.Snaps (5), "music.app", Make_Digest (16#B1#), Ok);
      SS.Put_Setting (M.Snaps (5), "audio.rate", "48000", Ok);

      --  #6 Studio Recorder + Archive Manager (Active!)
      Make_Snap (6, 6, 5, 1_765_920_000, "After Studio Mixer & Archive Manager", SS.Recorded, True);
      M.Snaps (6).Pins := M.Snaps (5).Pins;
      M.Snaps (6).Count := M.Snaps (5).Count;
      M.Snaps (6).Settings := M.Snaps (5).Settings;
      M.Snaps (6).Setting_Total := M.Snaps (5).Setting_Total;
      SS.Put_Pin (M.Snaps (6), "desktop.svc",     Make_Digest (16#A1#), Ok);
      SS.Put_Pin (M.Snaps (6), "audio-mixer.app", Make_Digest (16#B2#), Ok);
      SS.Put_Pin (M.Snaps (6), "archives.app",    Make_Digest (16#B3#), Ok);
      SS.Put_Setting (M.Snaps (6), "audio.hpf_hz", "80", Ok);
      SS.Put_Setting (M.Snaps (6), "archives.confined", "spark-enforced", Ok);

      pragma Unreferenced (Ok);
      M.Active_Snap := 6;
      M.Selected_Snap := 6;
   end Seed_Snapshots;

   procedure Initialize (M : in out Storage_State) is
   begin
      M.Tab := Tab_Disk_Usage;
      M.Volume_Idx := 1;
      M.Scanning := False;
      M.Scan_Pct := 100;
      M.Scan_Cursor := 0;
      M.Snap_Detail := Detail_Diff;
      M.Try_Active := False;
      M.Try_Prev_Snap := 1;
      M.Try_Remain_Sec := 0;
      M.Profile_Filter := 0;
      M.Pkg_Filter := [others => ' '];
      M.Pkg_Filter_Len := 0;
      M.Last_GC_Freed_MB := 0;
      M.Last_GC_Count := 0;

      Seed_Storehouse_Packages (M);
      Seed_Snapshots (M);
      Seed_Dirs (M, 1);

      Set_Status
        (M,
         "Scan complete (0.4s)  |  " & Format_MB_GB (Free_MB (M))
         & " free  |  Snapshot #" & Trim_Nat (Natural (M.Snaps (M.Active_Snap).Number)) & " active");
   end Initialize;

   procedure Select_Volume (M : in out Storage_State; Vol : Positive) is
   begin
      M.Volume_Idx := (if Vol <= 2 then Vol else 1);
      Seed_Dirs (M, M.Volume_Idx);
      Set_Status
        (M,
         (if M.Volume_Idx = 1 then "Volume NVMe0 (@system & @home)" else "Volume NVMe1 (Media Scratch)")
         & "  |  " & Format_MB_GB (Free_MB (M)) & " free");
   end Select_Volume;

   ----------------------------------------------------------------------------
   --  Tab 1: Incremental Non-Blocking Scan & Tree Navigation
   ----------------------------------------------------------------------------
   procedure Start_Scan (M : in out Storage_State) is
   begin
      M.Scanning := True;
      M.Scan_Cursor := 0;
      M.Scan_Pct := 0;
      Set_Status (M, "Scanning volume directories incrementally...");
   end Start_Scan;

   function Step_Scan (M : in out Storage_State) return Boolean is
   begin
      if not M.Scanning then
         return False;
      end if;
      M.Scan_Cursor := M.Scan_Cursor + 2;
      if M.Scan_Cursor >= M.Dir_Total or else M.Dir_Total = 0 then
         M.Scanning := False;
         M.Scan_Pct := 100;
         if M.Volume_Idx = 1 then
            Sync_Directory_Totals (M);
         end if;
         Set_Status
           (M,
            "Scan complete  |  " & Format_MB_GB (Free_MB (M))
            & " free  |  Reclaimable GC: " & Format_MB_GB (Reclaimable_MB (M)));
         return False;
      end if;
      M.Scan_Pct := (M.Scan_Cursor * 100) / M.Dir_Total;
      return True;
   end Step_Scan;

   procedure Toggle_Dir (M : in out Storage_State; I : Dir_Index) is
   begin
      if I <= M.Dir_Total and then M.Dirs (I).Expandable then
         M.Dirs (I).Expanded := not M.Dirs (I).Expanded;
      end if;
   end Toggle_Dir;

   procedure Expand_Dir (M : in out Storage_State; I : Dir_Index; Open : Boolean) is
   begin
      if I <= M.Dir_Total and then M.Dirs (I).Expandable then
         M.Dirs (I).Expanded := Open;
      end if;
   end Expand_Dir;

   ----------------------------------------------------------------------------
   --  Tab 2: System Snapshots Operations
   ----------------------------------------------------------------------------
   procedure Record_Snapshot (M : in out Storage_State; Label : String) is
   begin
      if M.Snap_Total = MAX_SNAPSHOTS then
         Set_Status (M, "Snapshot table full (run GC or unstar older snapshots)");
         return;
      end if;
      declare
         Ok       : Boolean := False;
         Prev_Idx : constant Snap_Index := M.Active_Snap;
         New_Idx  : constant Snap_Index := M.Snap_Total + 1;
         New_Num  : constant SS.Snapshot_Number := M.Snaps (Prev_Idx).Number + 1;
      begin
         M.Snap_Total := New_Idx;
         M.Snaps (New_Idx) := M.Snaps (Prev_Idx);
         M.Snaps (New_Idx).Number := New_Num;
         M.Snaps (New_Idx).Previous := M.Snaps (Prev_Idx).Number;
         M.Snaps (New_Idx).Created_At := M.Snaps (Prev_Idx).Created_At + 3600;
         M.Snaps (New_Idx).Origin := SS.Recorded;
         M.Snaps (New_Idx).Starred := False;
         SS.Set_Label (M.Snaps (New_Idx), (if Label'Length > 0 then Label else "Manual Snapshot"));
         SS.Put_Pin (M.Snaps (New_Idx), "storage.app", Make_Digest (Interfaces.Unsigned_8 (New_Num + 16#50#)), Ok);
         pragma Unreferenced (Ok);
         M.Active_Snap := New_Idx;
         M.Selected_Snap := New_Idx;
         if M.Volume_Idx = 1 then
            Sync_Directory_Totals (M);
         end if;
         Set_Status (M, "Recorded Snapshot #" & Trim_Nat (Natural (New_Num)) & " (" & SS.Label_Text (M.Snaps (New_Idx)) & ")");
      end;
   end Record_Snapshot;

   procedure Switch_Snapshot (M : in out Storage_State; Idx : Snap_Index) is
   begin
      if Idx <= M.Snap_Total then
         M.Active_Snap := Idx;
         M.Selected_Snap := Idx;
         M.Try_Active := False;
         M.Try_Remain_Sec := 0;
         Set_Status
           (M, "Activated Snapshot #" & Trim_Nat (Natural (M.Snaps (Idx).Number))
            & " - " & SS.Label_Text (M.Snaps (Idx)));
      end if;
   end Switch_Snapshot;

   procedure Start_Try_It (M : in out Storage_State; Idx : Snap_Index; Seconds : Positive := 60) is
   begin
      if Idx <= M.Snap_Total and then Idx /= M.Active_Snap then
         M.Try_Prev_Snap := M.Active_Snap;
         M.Active_Snap := Idx;
         M.Selected_Snap := Idx;
         M.Try_Active := True;
         M.Try_Remain_Sec := Seconds;
         Set_Status
           (M, "Try-It active on Snapshot #" & Trim_Nat (Natural (M.Snaps (Idx).Number))
            & " (auto-reverts in " & Trim_Nat (Seconds) & "s unless Kept)");
      end if;
   end Start_Try_It;

   procedure Keep_Try_It (M : in out Storage_State) is
   begin
      if M.Try_Active then
         M.Try_Active := False;
         M.Try_Remain_Sec := 0;
         Set_Status
           (M, "Confirmed Snapshot #" & Trim_Nat (Natural (M.Snaps (M.Active_Snap).Number))
            & " permanently");
      end if;
   end Keep_Try_It;

   procedure Revert_Try_It (M : in out Storage_State) is
   begin
      if M.Try_Active then
         M.Active_Snap := M.Try_Prev_Snap;
         M.Selected_Snap := M.Try_Prev_Snap;
         M.Try_Active := False;
         M.Try_Remain_Sec := 0;
         Set_Status
           (M, "Reverted safely back to Snapshot #"
            & Trim_Nat (Natural (M.Snaps (M.Active_Snap).Number)));
      end if;
   end Revert_Try_It;

   procedure Tick_Try_It (M : in out Storage_State; Elapsed_Sec : Positive := 1) is
   begin
      if not M.Try_Active then
         return;
      end if;
      if Elapsed_Sec >= M.Try_Remain_Sec then
         Revert_Try_It (M);
      else
         M.Try_Remain_Sec := M.Try_Remain_Sec - Elapsed_Sec;
      end if;
   end Tick_Try_It;

   procedure Toggle_Star (M : in out Storage_State; Idx : Snap_Index) is
   begin
      if Idx <= M.Snap_Total then
         M.Snaps (Idx).Starred := not M.Snaps (Idx).Starred;
         Set_Status
           (M, "Snapshot #" & Trim_Nat (Natural (M.Snaps (Idx).Number))
            & (if M.Snaps (Idx).Starred then " starred (protected from GC)" else " unstarred"));
      end if;
   end Toggle_Star;

   function Compute_Selected_Diff (M : Storage_State) return SSD.Snapshot_Diff is
   begin
      if M.Snap_Total = 0 then
         return (others => <>);
      end if;
      declare
         Sel : constant Snap_Index := (if M.Selected_Snap <= M.Snap_Total then M.Selected_Snap else 1);
      begin
         if Sel /= M.Active_Snap then
            return SSD.Compare (From => M.Snaps (M.Active_Snap), To => M.Snaps (Sel));
         elsif Sel > 1 then
            return SSD.Compare (From => M.Snaps (Sel - 1), To => M.Snaps (Sel));
         else
            return SSD.Compare (From => (others => <>), To => M.Snaps (1));
         end if;
      end;
   end Compute_Selected_Diff;

   function Export_Selected_Declarative (M : Storage_State) return String is
   begin
      if M.Snap_Total = 0 then
         return "";
      end if;
      declare
         Sel : constant Snap_Index := (if M.Selected_Snap <= M.Snap_Total then M.Selected_Snap else 1);
      begin
         --  Structurally secret-free GitOps export (zero config_db / zero secrets_vault!)
         return SS.Export_Declarative (M.Snaps (Sel));
      end;
   end Export_Selected_Declarative;

   ----------------------------------------------------------------------------
   --  Tab 3: Storehouse & Packages Operations
   ----------------------------------------------------------------------------
   procedure Set_Profile_Filter (M : in out Storage_State; Profile_Idx : Natural) is
   begin
      M.Profile_Filter := (if Profile_Idx <= 3 then Profile_Idx else 0);
   end Set_Profile_Filter;

   procedure Set_Pkg_Filter (M : in out Storage_State; Query : String) is
      L : constant Natural := Natural'Min (Query'Length, M.Pkg_Filter'Length);
   begin
      M.Pkg_Filter := [others => ' '];
      if L > 0 then
         M.Pkg_Filter (1 .. L) := Query (Query'First .. Query'First + L - 1);
      end if;
      M.Pkg_Filter_Len := L;
   end Set_Pkg_Filter;

   function Pkg_Matches_Filter (M : Storage_State; I : Pkg_Index) return Boolean is
   begin
      if I > M.Pkg_Total or else not M.Pkgs (I).Active then
         return False;
      end if;
      declare
         P : Storehouse_Pkg renames M.Pkgs (I);
         Pr : constant String := Pkg_Profile (P);
      begin
         if M.Profile_Filter = 1 and then Pr /= "system" then
            return False;
         elsif M.Profile_Filter = 2 and then Pr /= "desktop" then
            return False;
         elsif M.Profile_Filter = 3 and then Pr /= "user-apps" then
            return False;
         end if;
         if M.Pkg_Filter_Len > 0 then
            declare
               Q : constant String := M.Pkg_Filter (1 .. M.Pkg_Filter_Len);
            begin
               return Contains_CI (Pkg_Name (P), Q)
                 or else Contains_CI (Pr, Q)
                 or else Contains_CI (Short_Digest (P.Digest), Q);
            end;
         end if;
         return True;
      end;
   end Pkg_Matches_Filter;

   procedure Toggle_Pkg_Pin (M : in out Storage_State; I : Pkg_Index) is
   begin
      if I > M.Pkg_Total or else not M.Pkgs (I).Active then
         return;
      end if;
      declare
         P : Storehouse_Pkg renames M.Pkgs (I);
      begin
         if P.GC_State = GC_Unreferenced then
            P.GC_State := GC_Active_Pin;
            Set_Status (M, "Pinned " & Pkg_Name (P) & " (gen " & SP.Image (P.Generation) & ") into active profile");
         elsif P.GC_State = GC_Active_Pin then
            P.GC_State := GC_Unreferenced;
            Set_Status (M, "Unpinned " & Pkg_Name (P) & " (eligible for Storehouse GC)");
         else
            P.GC_State := GC_Active_Pin;
            Set_Status (M, "Promoted " & Pkg_Name (P) & " to active pin");
         end if;
         if M.Volume_Idx = 1 then
            Sync_Directory_Totals (M);
         end if;
      end;
   end Toggle_Pkg_Pin;

   procedure Run_Storehouse_GC (M : in out Storage_State; Freed_MB : out Natural; Removed : out Natural) is
      Write_I : Natural := 0;
   begin
      Freed_MB := 0;
      Removed := 0;
      for I in 1 .. M.Pkg_Total loop
         if M.Pkgs (I).Active and then M.Pkgs (I).GC_State = GC_Unreferenced then
            Freed_MB := Freed_MB + M.Pkgs (I).Size_MB;
            Removed := Removed + 1;
         elsif M.Pkgs (I).Active then
            Write_I := Write_I + 1;
            if Write_I /= I then
               M.Pkgs (Write_I) := M.Pkgs (I);
            end if;
         end if;
      end loop;
      M.Pkg_Total := Write_I;
      if M.Pkg_Total > 0 and then M.Selected_Pkg > M.Pkg_Total then
         M.Selected_Pkg := 1;
      end if;
      M.Last_GC_Freed_MB := Freed_MB;
      M.Last_GC_Count := Removed;
      if M.Volume_Idx = 1 then
         Sync_Directory_Totals (M);
      end if;
      if Removed > 0 then
         Set_Status
           (M, "Storehouse GC reclaimed " & Format_MB_GB (Freed_MB)
            & " (" & Trim_Nat (Removed) & " unreferenced objects); starred snapshots preserved");
      else
         Set_Status (M, "Storehouse GC: 0 unreferenced objects (all pinned by active/starred snapshots)");
      end if;
   end Run_Storehouse_GC;

   procedure Verify_All_Signatures (M : in out Storage_State; Verified : out Natural) is
   begin
      Verified := 0;
      for I in 1 .. M.Pkg_Total loop
         if M.Pkgs (I).Active and then M.Pkgs (I).Signed_OK then
            Verified := Verified + 1;
         end if;
      end loop;
      Set_Status
        (M, "SIGN-001 verification: " & Trim_Nat (Verified) & "/"
         & Trim_Nat (M.Pkg_Total) & " Storehouse objects verified (ECDSA P-384 + SHA-384)");
   end Verify_All_Signatures;
end Storage_Model;
