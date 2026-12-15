------------------------------------------------------------------------------
--  CuBit Bridge
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with Bridge_Topology;
with CuBit.Child_Exits;
with CuBit.Control_Events;
with CuBit.Launch_Arguments;
with CuBit.Launch_Grants;
with CuBit.Launching;
with CuBit.Monotonic;
with CuBit.Process_IDs;
with CuBit.Settings;
with CuBit.Settings.Inspection;
with Domain_Identities;
with Remote_Log;
with Startup;

package body Bridge_Workloads is
   package BT  renames Bridge_Topology;
   package DI  renames Domain_Identities;
   package LA  renames CuBit.Launch_Arguments;
   package LG  renames CuBit.Launch_Grants;
   package SI  renames CuBit.Settings.Inspection;

   use type CuBit.Launching.Launch_Result;
   use type CuBit.Launching.Control_Result;
   use type CuBit.Child_Exits.Termination_Kind;
   use type CuBit.Settings.Change_Outcome;
   use type CuBit.Settings.Outcome;
   use type DI.Domain_Identity;

   Max_Workloads : constant := 16;
   Max_Restarts  : constant := 5;
   Backoff_Ms    : constant Unsigned_64 := 1_500;

   type Workload_State is (WL_Running, WL_Restarting, WL_Stopped, WL_Exited, WL_Failed);

   type Workload_Entry is record
      Used            : Boolean := False;
      Id              : Unsigned_32 := 0;
      Domain_Word     : Unsigned_64 := 0;
      Zone_Label      : String (1 .. 24) := [others => ' '];
      Zone_Len        : Natural range 0 .. 24 := 0;
      Program         : String (1 .. 64) := [others => ' '];
      Prog_Len        : Natural range 0 .. 64 := 0;
      Policy          : Restart_Policy := Restart_Never;
      State           : Workload_State := WL_Stopped;
      Child           : CuBit.Launching.Child;
      Pid_Word        : Unsigned_64 := 0;
      Started_Ms      : Unsigned_64 := 0;
      Next_Restart_Ms : Unsigned_64 := 0;
      Restarts        : Natural := 0;
      Last_Exit_Code  : Unsigned_32 := 0;
   end record;

   Workloads      : array (1 .. Max_Workloads) of Workload_Entry;
   Next_Id        : Unsigned_32 := 1;
   Reconciled     : Boolean := False;

   --  Package-level scratch buffers for config.svc reads/writes (tiny stack).
   Cfg_Text       : CuBit.Settings.Text;
   Launch_Block   : LA.Builder;
   Empty_Grants   : constant LG.Bytes (1 .. 0) := [others => 0];

   function Now_Ms return Unsigned_64 is (CuBit.Monotonic.Milliseconds);

   function Parse_Restart_Policy (S : String) return Restart_Policy is
   begin
      if S = "always" or else S = "Always" then
         return Restart_Always;
      elsif S = "on-failure" or else S = "on_failure" or else S = "On_Failure" then
         return Restart_On_Failure;
      else
         return Restart_Never;
      end if;
   end Parse_Restart_Policy;

   function Policy_Name (P : Restart_Policy) return String is
     (case P is
         when Restart_Always     => "always",
         when Restart_On_Failure => "on-failure",
         when Restart_Never      => "never");

   function State_Name (S : Workload_State) return String is
     (case S is
         when WL_Running    => "running",
         when WL_Restarting => "restarting",
         when WL_Stopped    => "stopped",
         when WL_Exited     => "exited",
         when WL_Failed     => "failed");

   function Trim_U64 (V : Unsigned_64) return String is
      S : constant String := Unsigned_64'Image (V);
   begin
      return (if S'Length > 0 and then S (S'First) = ' ' then S (S'First + 1 .. S'Last) else S);
   end Trim_U64;

   procedure Copy_Bounded (Dst : out String; Dst_Len : out Natural; Src : String) is
      N : constant Natural := Natural'Min (Src'Length, Dst'Length);
   begin
      Dst := [others => ' '];
      if N > 0 then
         Dst (Dst'First .. Dst'First + N - 1) := Src (Src'First .. Src'First + N - 1);
      end if;
      Dst_Len := N;
   end Copy_Bounded;

   function Valid_Program_Name (S : String) return Boolean is
   begin
      if S'Length = 0 or else S'Length > 64 then
         return False;
      end if;
      for I in S'Range loop
         if S (I) not in '!' .. '~' or else S (I) = '\' then
            return False;
         end if;
         if I > S'First and then S (I - 1) = '.' and then S (I) = '.' then
            return False;
         end if;
      end loop;
      return True;
   end Valid_Program_Name;

   procedure Make_Slug (Label : String; Out_Buf : out String; Out_Len : out Natural) is
   begin
      Out_Buf := [others => ' '];
      Out_Len := 0;
      for C of Label loop
         exit when Out_Len = Out_Buf'Length;
         if C in 'A' .. 'Z' then
            Out_Len := Out_Len + 1;
            Out_Buf (Out_Buf'First + Out_Len - 1) := Character'Val (Character'Pos (C) + 32);
         elsif C in 'a' .. 'z' | '0' .. '9' | '-' | '_' then
            Out_Len := Out_Len + 1;
            Out_Buf (Out_Buf'First + Out_Len - 1) := C;
         elsif C in ' ' | '.' | '/' then
            Out_Len := Out_Len + 1;
            Out_Buf (Out_Buf'First + Out_Len - 1) := '-';
         end if;
      end loop;
   end Make_Slug;

   procedure Spawn_Into_Slot (Slot : Positive; OK : out Boolean) is
      W        : Workload_Entry renames Workloads (Slot);
      Prog     : constant String := W.Program (1 .. W.Prog_Len);
      Len      : LA.Present_Length;
      Added    : Boolean := False;
      Res      : CuBit.Launching.Launch_Result;
      Failure  : LA.Launch_Failure;
      Child    : CuBit.Launching.Child;
   begin
      OK := False;
      if not Startup.Process_Manager.Present then
         W.State := WL_Failed;
         return;
      end if;
      LA.Start (Launch_Block);
      LA.Add_Argument (Launch_Block, Prog, Added);
      if Added then
         LA.Finish (Launch_Block, Len, Added);
      end if;
      if not Added then
         W.State := WL_Failed;
         return;
      end if;
      CuBit.Launching.Launch
        (Through       => CuBit.Launching.Using (Startup.Process_Manager),
         Program       => Prog,
         Arguments     => Launch_Block.Data (1 .. Len),
         Grants        => Empty_Grants,
         Started       => Child,
         Result        => Res,
         Failure       => Failure,
         Target_Domain => W.Domain_Word);
      if Res = CuBit.Launching.Launched then
         W.Child      := Child;
         W.Pid_Word   := CuBit.Process_IDs.To_Word (Child.Process);
         W.State      := WL_Running;
         W.Started_Ms := Now_Ms;
         OK           := True;
         Remote_Log.Note
           ("bridge.workload: launched " & Prog &
            " zone=" & W.Zone_Label (1 .. W.Zone_Len) &
            " id=" & Trim_U64 (Unsigned_64 (W.Id)));
      else
         W.State := WL_Failed;
         Remote_Log.Note
           ("bridge.workload: launch refused " & Prog &
            " zone=" & W.Zone_Label (1 .. W.Zone_Len));
      end if;
   end Spawn_Into_Slot;

   procedure Launch_Workload
     (Domain_Word : Unsigned_64;
      Zone_Label  : String;
      Program     : String;
      Policy      : Restart_Policy;
      Workload_Id : out Unsigned_32;
      Pid_Word    : out Unsigned_64;
      OK          : out Boolean)
   is
      Target : constant DI.Domain_Identity := DI.From_Word (Domain_Word);
      Slot   : Natural := 0;
   begin
      Workload_Id := 0;
      Pid_Word    := 0;
      OK          := False;

      --  Never allow Bridge workload APIs to spawn into No_Domain or System_Domain.
      if Domain_Word <= 1
        or else Target = DI.No_Domain
        or else Target = DI.System_Domain
        or else not Valid_Program_Name (Program)
      then
         return;
      end if;

      Pump;

      for I in Workloads'Range loop
         if not Workloads (I).Used then
            Slot := I;
            exit;
         end if;
      end loop;
      if Slot = 0 then
         --  Reclaim a stopped/exited/failed slot if table is full.
         for I in Workloads'Range loop
            if Workloads (I).State in WL_Stopped | WL_Exited | WL_Failed then
               Slot := I;
               exit;
            end if;
         end loop;
      end if;
      if Slot = 0 then
         return;
      end if;

      Workloads (Slot) := (others => <>);
      Workloads (Slot).Used := True;
      Workloads (Slot).Id := Next_Id;
      Next_Id := (if Next_Id = Unsigned_32'Last then 1 else Next_Id + 1);
      Workloads (Slot).Domain_Word := Domain_Word;
      Copy_Bounded (Workloads (Slot).Zone_Label, Workloads (Slot).Zone_Len, Zone_Label);
      Copy_Bounded (Workloads (Slot).Program, Workloads (Slot).Prog_Len, Program);
      Workloads (Slot).Policy := Policy;

      Spawn_Into_Slot (Slot, OK);
      if OK then
         Workload_Id := Workloads (Slot).Id;
         Pid_Word    := Workloads (Slot).Pid_Word;
      else
         Workloads (Slot).Used := False;
      end if;
   end Launch_Workload;

   procedure Stop_Slot (Slot : Positive) is
      W       : Workload_Entry renames Workloads (Slot);
      Ctl_Res : CuBit.Launching.Control_Result;
      End_Res : CuBit.Launching.Launch_Result;
   begin
      if W.State = WL_Running then
         CuBit.Launching.Send_Control (W.Child, CuBit.Control_Events.Stop, Ctl_Res);
         CuBit.Launching.End_Child (W.Child, End_Res);
         CuBit.Launching.Release (W.Child);
         if Ctl_Res = CuBit.Launching.Sent or else End_Res = CuBit.Launching.Launched then
            null;
         end if;
      end if;
      W.State := WL_Stopped;
      Remote_Log.Note
        ("bridge.workload: stopped " & W.Program (1 .. W.Prog_Len) &
         " id=" & Trim_U64 (Unsigned_64 (W.Id)));
   end Stop_Slot;

   procedure Stop_Workload (Workload_Id : Unsigned_32; Found : out Boolean) is
   begin
      Found := False;
      if Workload_Id = 0 then
         return;
      end if;
      for I in Workloads'Range loop
         if Workloads (I).Used and then Workloads (I).Id = Workload_Id then
            Stop_Slot (I);
            Found := True;
            return;
         end if;
      end loop;
   end Stop_Workload;

   procedure Stop_Zone_Workloads (Domain_Word : Unsigned_64) is
   begin
      if Domain_Word <= 1 then
         return;
      end if;
      for I in Workloads'Range loop
         if Workloads (I).Used and then Workloads (I).Domain_Word = Domain_Word then
            Stop_Slot (I);
         end if;
      end loop;
   end Stop_Zone_Workloads;

   procedure Pump is
      Now   : constant Unsigned_64 := Now_Ms;
      Ended : Boolean;
      Rep   : CuBit.Child_Exits.Report;
      Re_OK : Boolean;
   begin
      for I in Workloads'Range loop
         if Workloads (I).Used then
            if Workloads (I).State = WL_Running then
               CuBit.Launching.Poll_Exit (Workloads (I).Child, Ended, Rep);
               if Ended then
                  Workloads (I).Last_Exit_Code := Unsigned_32 (Rep.Code);
                  declare
                     Want_Restart : constant Boolean :=
                       Workloads (I).Restarts < Max_Restarts
                       and then (Workloads (I).Policy = Restart_Always
                                 or else (Workloads (I).Policy = Restart_On_Failure
                                          and then (Rep.Kind /= CuBit.Child_Exits.Exited
                                                    or else Rep.Code /= 0)));
                  begin
                     if Want_Restart then
                        Workloads (I).State := WL_Restarting;
                        Workloads (I).Next_Restart_Ms := Now + Backoff_Ms;
                        Remote_Log.Note
                          ("bridge.workload: exited id=" & Trim_U64 (Unsigned_64 (Workloads (I).Id)) &
                           " scheduling restart #" & Trim_U64 (Unsigned_64 (Workloads (I).Restarts + 1)));
                     else
                        Workloads (I).State :=
                          (if Rep.Kind = CuBit.Child_Exits.Exited and then Rep.Code = 0
                           then WL_Exited else WL_Failed);
                     end if;
                  end;
               end if;
            elsif Workloads (I).State = WL_Restarting and then Now >= Workloads (I).Next_Restart_Ms then
               Workloads (I).Restarts := Workloads (I).Restarts + 1;
               Spawn_Into_Slot (I, Re_OK);
               if not Re_OK then
                  Workloads (I).State := WL_Failed;
               end if;
            end if;
         end if;
      end loop;
   end Pump;

   procedure Append_Workloads_JSON
     (Buf        : in out String;
      Len        : in out Natural;
      Vis        : BP.Visibility_Mode;
      Viewer_Dom : Unsigned_64)
   is
      First : Boolean := True;
   begin
      Pump;
      for I in Workloads'Range loop
         if Workloads (I).Used
           and then BP.Zone_Visible (Vis, Viewer_Dom, Workloads (I).Domain_Word, 0, False)
         then
            declare
               W : Workload_Entry renames Workloads (I);
            begin
               if not First then
                  BT.Append_Text (Buf, Len, ",");
               end if;
               First := False;
               BT.Append_Text (Buf, Len, "{""id"":");
               BT.Append_U64 (Buf, Len, Unsigned_64 (W.Id));
               BT.Append_Text (Buf, Len, ",""domain"":""");
               BT.Append_Hex64 (Buf, Len, W.Domain_Word);
               BT.Append_Text (Buf, Len, """,""zone"":");
               BT.Append_JSON_String (Buf, Len, W.Zone_Label (1 .. W.Zone_Len));
               BT.Append_Text (Buf, Len, ",""program"":");
               BT.Append_JSON_String (Buf, Len, W.Program (1 .. W.Prog_Len));
               BT.Append_Text (Buf, Len, ",""policy"":");
               BT.Append_JSON_String (Buf, Len, Policy_Name (W.Policy));
               BT.Append_Text (Buf, Len, ",""state"":");
               BT.Append_JSON_String (Buf, Len, State_Name (W.State));
               BT.Append_Text (Buf, Len, ",""pid"":""");
               BT.Append_Hex64 (Buf, Len, W.Pid_Word);
               BT.Append_Text (Buf, Len, """,""restarts"":");
               BT.Append_U64 (Buf, Len, Unsigned_64 (W.Restarts));
               BT.Append_Text (Buf, Len, ",""exit_code"":");
               BT.Append_U64 (Buf, Len, Unsigned_64 (W.Last_Exit_Code));
               BT.Append_Text (Buf, Len, ",""started_ms"":");
               BT.Append_U64 (Buf, Len, W.Started_Ms);
               BT.Append_Text (Buf, Len, "}");
            end;
         end if;
      end loop;
   end Append_Workloads_JSON;

   ---------------------------------------------------------------------------
   --  Reboot-Persistent Blueprint Store (config.svc `bridge.blueprint.zone.*`)
   ---------------------------------------------------------------------------
   BP_Prefix : constant String := "bridge.blueprint.zone.";

   procedure Persist_Zone_Blueprint
     (Label       : String;
      Color_Hex   : String;
      Net_Mode    : String;
      Shielded    : Boolean;
      Headless    : Boolean;
      Ephemeral   : Boolean;
      Allow_Write : Boolean;
      Require_HW  : Boolean;
      Port_First  : Unsigned_16;
      Port_Last   : Unsigned_16;
      Workload    : String;
      Policy      : Restart_Policy;
      Saved       : out Boolean)
   is
      Slug     : String (1 .. 32);
      Slug_Len : Natural;
      Val_Buf  : String (1 .. 512) := [others => ' '];
      Val_Len  : Natural := 0;
      Outcome  : CuBit.Settings.Change_Outcome;
   begin
      Saved := False;
      Make_Slug (Label, Slug, Slug_Len);
      if Slug_Len = 0 then
         return;
      end if;
      BT.Append_Text (Val_Buf, Val_Len, "label=" & Label);
      BT.Append_Text (Val_Buf, Val_Len, " net=" & (if Net_Mode'Length > 0 then Net_Mode else "none"));
      BT.Append_Text (Val_Buf, Val_Len, " color=" & (if Color_Hex'Length > 0 then Color_Hex else "#10b981"));
      BT.Append_Text (Val_Buf, Val_Len, " shielded=" & (if Shielded then "true" else "false"));
      BT.Append_Text (Val_Buf, Val_Len, " headless=" & (if Headless then "true" else "false"));
      BT.Append_Text (Val_Buf, Val_Len, " ephemeral=" & (if Ephemeral then "true" else "false"));
      BT.Append_Text (Val_Buf, Val_Len, " write=" & (if Allow_Write then "true" else "false"));
      BT.Append_Text (Val_Buf, Val_Len, " hw=" & (if Require_HW then "true" else "false"));
      BT.Append_Text (Val_Buf, Val_Len, " p1=" & Trim_U64 (Unsigned_64 (Port_First)));
      BT.Append_Text (Val_Buf, Val_Len, " p2=" & Trim_U64 (Unsigned_64 (Port_Last)));
      if Workload'Length > 0 and then Valid_Program_Name (Workload) then
         BT.Append_Text (Val_Buf, Val_Len, " workload=" & Workload);
         BT.Append_Text (Val_Buf, Val_Len, " restart=" & Policy_Name (Policy));
      end if;

      SI.Write (Startup.Settings.Inspector, BP_Prefix & Slug (1 .. Slug_Len),
                Val_Buf (1 .. Val_Len), Outcome);
      Saved := (Outcome = CuBit.Settings.Done);
      if Saved then
         Remote_Log.Note ("bridge.blueprint: persisted " & BP_Prefix & Slug (1 .. Slug_Len));
      end if;
   end Persist_Zone_Blueprint;

   procedure Remove_Zone_Blueprint (Label : String; Removed : out Boolean) is
      Slug     : String (1 .. 32);
      Slug_Len : Natural;
      Outcome  : CuBit.Settings.Change_Outcome;
   begin
      Removed := False;
      Make_Slug (Label, Slug, Slug_Len);
      if Slug_Len = 0 then
         return;
      end if;
      SI.Delete (Startup.Settings.Inspector, BP_Prefix & Slug (1 .. Slug_Len), Outcome);
      Removed := (Outcome = CuBit.Settings.Done);
      if Removed then
         Remote_Log.Note ("bridge.blueprint: deleted " & BP_Prefix & Slug (1 .. Slug_Len));
      end if;
   end Remove_Zone_Blueprint;

   procedure Append_Persisted_JSON
     (Buf : in out String;
      Len : in out Natural)
   is
      First   : Boolean := True;
      List_OK : CuBit.Settings.Outcome;

      procedure Emit_Key (Key : String) is
         Read_OK : CuBit.Settings.Outcome;
      begin
         SI.Read (Startup.Settings.Inspector, Key, Cfg_Text, Read_OK);
         if Read_OK = CuBit.Settings.Present then
            if not First then
               BT.Append_Text (Buf, Len, ",");
            end if;
            First := False;
            BT.Append_Text (Buf, Len, "{""key"":");
            BT.Append_JSON_String (Buf, Len, Key);
            BT.Append_Text (Buf, Len, ",""spec"":");
            BT.Append_JSON_String (Buf, Len, Cfg_Text.Data (1 .. Cfg_Text.Length));
            BT.Append_Text (Buf, Len, "}");
         end if;
      end Emit_Key;

      procedure Scan is new SI.For_Each (Emit_Key);
   begin
      Scan (Startup.Settings.Inspector, BP_Prefix, List_OK);
      if List_OK = CuBit.Settings.Present then
         null;
      end if;
   end Append_Persisted_JSON;

   procedure Reconcile_On_Boot is
      List_OK : CuBit.Settings.Outcome;

      procedure Parse_Dec (S : String; Val : out Unsigned_16) is
         Acc : Unsigned_32 := 0;
      begin
         Val := 0;
         for C of S loop
            exit when C not in '0' .. '9';
            Acc := Acc * 10 + Unsigned_32 (Character'Pos (C) - Character'Pos ('0'));
            if Acc > 65_535 then
               Val := 65_535;
               return;
            end if;
         end loop;
         Val := Unsigned_16 (Acc);
      end Parse_Dec;

      function Parse_Hex_Color (S : String) return Unsigned_32 is
         First : constant Integer :=
           (if S'Length > 0 and then S (S'First) = '#' then S'First + 1 else S'First);
         Acc : Unsigned_32 := 0;
      begin
         if First > S'Last or else S'Last - First + 1 /= 6 then
            return 16#10B981#;
         end if;
         for I in First .. S'Last loop
            declare
               C : constant Character := S (I);
               D : Unsigned_32;
            begin
               if C in '0' .. '9' then
                  D := Unsigned_32 (Character'Pos (C) - Character'Pos ('0'));
               elsif C in 'a' .. 'f' then
                  D := Unsigned_32 (Character'Pos (C) - Character'Pos ('a') + 10);
               elsif C in 'A' .. 'F' then
                  D := Unsigned_32 (Character'Pos (C) - Character'Pos ('A') + 10);
               else
                  return 16#10B981#;
               end if;
               Acc := Shift_Left (Acc, 4) or D;
            end;
         end loop;
         return Acc;
      end Parse_Hex_Color;

      procedure Apply_Key (Key : String) is
         Read_OK     : CuBit.Settings.Outcome;
         Lbl         : String (1 .. 24) := [others => ' '];
         Lbl_Len     : Natural := 0;
         WL_Prog     : String (1 .. 64) := [others => ' '];
         WL_Len      : Natural := 0;
         Net_M       : Natural := 0;
         Color_RGB   : Unsigned_32 := 16#10B981#;
         Shielded    : Boolean := True;
         Headless    : Boolean := True;
         Ephemeral   : Boolean := False;
         Allow_Write : Boolean := True;
         Require_HW  : Boolean := False;
         P1, P2      : Unsigned_16 := 0;
         Policy      : Restart_Policy := Restart_On_Failure;
         New_Dom     : Unsigned_64 := 0;
         Sp_OK       : Boolean := False;
         WL_Id       : Unsigned_32 := 0;
         WL_Pid      : Unsigned_64 := 0;
         WL_OK       : Boolean := False;
      begin
         SI.Read (Startup.Settings.Inspector, Key, Cfg_Text, Read_OK);
         if Read_OK /= CuBit.Settings.Present or else Cfg_Text.Length = 0 then
            return;
         end if;
         declare
            S   : constant String := Cfg_Text.Data (1 .. Cfg_Text.Length);
            Pos : Integer := S'First;
         begin
            while Pos <= S'Last loop
               while Pos <= S'Last and then S (Pos) in ' ' | ASCII.HT loop
                  Pos := Pos + 1;
               end loop;
               exit when Pos > S'Last;
               declare
                  Start : constant Integer := Pos;
                  Eq    : Integer := 0;
               begin
                  while Pos <= S'Last and then S (Pos) not in ' ' | ASCII.HT loop
                     if S (Pos) = '=' and then Eq = 0 then
                        Eq := Pos;
                     end if;
                     Pos := Pos + 1;
                  end loop;
                  if Eq > Start and then Eq < Pos - 1 then
                     declare
                        K : constant String := S (Start .. Eq - 1);
                        V : constant String := S (Eq + 1 .. Pos - 1);
                     begin
                        if K = "label" then
                           Copy_Bounded (Lbl, Lbl_Len, V);
                        elsif K = "net" then
                           Net_M := (if V = "full" or else V = "lan" then 2
                                     elsif V = "web" or else V = "public" then 1 else 0);
                        elsif K = "color" then
                           Color_RGB := Parse_Hex_Color (V);
                        elsif K = "shielded" then
                           Shielded := (V = "true");
                        elsif K = "headless" then
                           Headless := (V = "true");
                        elsif K = "ephemeral" then
                           Ephemeral := (V = "true");
                        elsif K = "write" then
                           Allow_Write := (V = "true");
                        elsif K = "hw" then
                           Require_HW := (V = "true");
                        elsif K = "p1" then
                           Parse_Dec (V, P1);
                        elsif K = "p2" then
                           Parse_Dec (V, P2);
                        elsif K = "workload" then
                           Copy_Bounded (WL_Prog, WL_Len, V);
                        elsif K = "restart" then
                           Policy := Parse_Restart_Policy (V);
                        end if;
                     end;
                  end if;
               end;
            end loop;
         end;

         if Lbl_Len = 0 then
            return;
         end if;
         BT.Spawn_Zone
           (Parent_Word => 0,
            Label       => Lbl (1 .. Lbl_Len),
            Color_RGB   => Color_RGB,
            Net_Mode    => Net_M,
            Shielded    => Shielded,
            Headless    => Headless,
            Ephemeral   => Ephemeral,
            Allow_Write => Allow_Write,
            Require_HW  => Require_HW,
            Port_First  => P1,
            Port_Last   => P2,
            Sub_Path    => "",
            New_Domain  => New_Dom,
            OK          => Sp_OK);
         if Sp_OK then
            Remote_Log.Note ("bridge.blueprint: reconciled zone " & Lbl (1 .. Lbl_Len));
            if WL_Len > 0 then
               Launch_Workload
                 (Domain_Word => New_Dom,
                  Zone_Label  => Lbl (1 .. Lbl_Len),
                  Program     => WL_Prog (1 .. WL_Len),
                  Policy      => Policy,
                  Workload_Id => WL_Id,
                  Pid_Word    => WL_Pid,
                  OK          => WL_OK);
               if WL_OK and then WL_Id > 0 and then WL_Pid > 0 then
                  null;
               end if;
            end if;
         end if;
      end Apply_Key;

      procedure Scan is new SI.For_Each (Apply_Key);
   begin
      if Reconciled then
         return;
      end if;
      Reconciled := True;
      Scan (Startup.Settings.Inspector, BP_Prefix, List_OK);
      if List_OK = CuBit.Settings.Present then
         null;
      end if;
   end Reconcile_On_Boot;

end Bridge_Workloads;
