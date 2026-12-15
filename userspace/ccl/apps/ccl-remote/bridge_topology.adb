------------------------------------------------------------------------------
--  CuBit Bridge
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with System.Storage_Elements; use System.Storage_Elements;
with Bridge_Telemetry;
with Bridge_Workloads;
with Domain_Control_ABI;
with CuBit.Domain_Control_IPC;
with CuBit.Handles;
with CuBit.Handles.Services;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Process_Observer;
with Remote_Capture;
with Remote_Log;
with Remote_Transport;
with Startup;

package body Bridge_Topology is
   package DCA renames Domain_Control_ABI;
   package DCI renames CuBit.Domain_Control_IPC;
   package ML  renames CuBit.Memory_Loans;
   package PO  renames CuBit.Process_Observer;

   use type BP.Visibility_Mode;
   use type DCA.Authority_Flags;
   use type DCA.Trust_Map_Flags;

   Loan      : ML.Buffer := ML.Empty_Buffer;
   Loan_Init : Boolean := False;
   Max_Zones : constant := 64;
   Zone_Snap : array (1 .. Max_Zones) of DCA.Trust_Map_Entry;
   Next_Seg  : Unsigned_32 := 500;

   type Proc_Entry is record
      Pid        : Unsigned_64 := 0;
      Launcher   : Unsigned_64 := 0;
      State      : Unsigned_8  := 0;
      CPU        : Unsigned_8  := 0;
      Class      : Unsigned_8  := 0;
      Frames     : Unsigned_32 := 0;
      Started_Ms : Unsigned_64 := 0;
      Domain     : Unsigned_64 := 0;
      Name       : String (1 .. PO.Name_Bytes) := [others => ' '];
      Name_Len   : Natural range 0 .. PO.Name_Bytes := 0;
      Identity   : String (1 .. PO.Identity_Bytes) := [others => ' '];
      Ident_Len  : Natural range 0 .. PO.Identity_Bytes := 0;
   end record;
   Proc_Page_Snap : array (1 .. PO.Page_Records) of Proc_Entry;

   --  Bounded active operator / remote user session registry (Users & Activity layer)
   Max_Sessions : constant := 12;
   type Session_Record is record
      Used          : Boolean := False;
      Revoked       : Boolean := False;
      Name          : String (1 .. 48) := [others => ' '];
      Name_Len      : Natural range 0 .. 48 := 0;
      FP_Hex        : String (1 .. 16) := [others => '0'];
      FP_Len        : Natural range 0 .. 16 := 0;
      Auth          : String (1 .. 16) := [others => ' '];
      Auth_Len      : Natural range 0 .. 16 := 0;
      Domain_Word   : Unsigned_64 := 0;
      Scopes        : Remote_Consent.Scope_Mask := Remote_Consent.Scope_None;
      First_Seen_Ms : Unsigned_64 := 0;
      Last_Seen_Ms  : Unsigned_64 := 0;
      Requests      : Unsigned_64 := 0;
   end record;
   Sessions      : array (1 .. Max_Sessions) of Session_Record;
   Next_Sess_Idx : Positive := 1;

   --  Revoked operator fingerprint blocklist (16-hex short SAS prefixes)
   Max_Revoked_FPs : constant := 24;
   type Revoked_FP_Entry is record
      Used   : Boolean := False;
      FP_Hex : String (1 .. 16) := [others => '0'];
      FP_Len : Natural range 0 .. 16 := 0;
   end record;
   Revoked_FPs  : array (1 .. Max_Revoked_FPs) of Revoked_FP_Entry;
   Next_Rev_Idx : Positive := 1;

   --  Visible-zone cache populated per Build_Topology_JSON call for process filtering
   Visible_Zones      : array (1 .. Max_Zones) of Unsigned_64 := [others => 0];
   Visible_Zone_Count : Natural range 0 .. Max_Zones := 0;

   --  Bounded ring buffer of real Bridge audit & activity events
   Max_Activity : constant := 32;
   type Activity_Record is record
      Used        : Boolean := False;
      Time_Ms     : Unsigned_64 := 0;
      Domain_Word : Unsigned_64 := 0;
      Actor       : String (1 .. 40) := [others => ' '];
      Actor_Len   : Natural range 0 .. 40 := 0;
      Auth        : String (1 .. 12) := [others => ' '];
      Auth_Len    : Natural range 0 .. 12 := 0;
      Action      : String (1 .. 24) := [others => ' '];
      Action_Len  : Natural range 0 .. 24 := 0;
      Target      : String (1 .. 48) := [others => ' '];
      Target_Len  : Natural range 0 .. 48 := 0;
      Outcome     : String (1 .. 12) := [others => ' '];
      Outcome_Len : Natural range 0 .. 12 := 0;
   end record;
   Activity_Ring  : array (1 .. Max_Activity) of Activity_Record;
   Activity_Head  : Natural range 0 .. Max_Activity := 0;
   Activity_Count : Natural range 0 .. Max_Activity := 0;

   procedure Copy_Bounded (Dst : out String; Dst_Len : out Natural; Src : String) is
      N : constant Natural := Natural'Min (Src'Length, Dst'Length);
   begin
      Dst := [others => ' '];
      if N > 0 then
         Dst (Dst'First .. Dst'First + N - 1) := Src (Src'First .. Src'First + N - 1);
      end if;
      Dst_Len := N;
   end Copy_Bounded;

   procedure Touch_Session
     (Peer_Name       : String;
      Peer_FP_Hex     : String;
      Auth_Kind       : String;
      Agent_Domain    : DI.Domain_Identity;
      Approved_Scopes : Remote_Consent.Scope_Mask)
   is
      Now_Ms : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Dom_W  : constant Unsigned_64 :=
        (if DI."=" (Agent_Domain, DI.No_Domain) then 0 else DI.To_Word (Agent_Domain));
      Slot   : Natural := 0;
      FP_N   : constant Natural := Natural'Min (Peer_FP_Hex'Length, 16);
      Nm_N   : constant Natural := Natural'Min (Peer_Name'Length, 48);
   begin
      if Nm_N = 0 and then FP_N = 0 then
         return;
      end if;
      for I in Sessions'Range loop
         if Sessions (I).Used
           and then Sessions (I).FP_Len = FP_N
           and then Sessions (I).Name_Len = Nm_N
           and then Sessions (I).FP_Hex (1 .. FP_N) = Peer_FP_Hex (Peer_FP_Hex'First .. Peer_FP_Hex'First + FP_N - 1)
           and then Sessions (I).Name (1 .. Nm_N) = Peer_Name (Peer_Name'First .. Peer_Name'First + Nm_N - 1)
         then
            Slot := I;
            exit;
         end if;
      end loop;
      if Slot = 0 then
         Slot := Next_Sess_Idx;
         Next_Sess_Idx := (if Next_Sess_Idx = Max_Sessions then 1 else Next_Sess_Idx + 1);
         Sessions (Slot) := (others => <>);
         Sessions (Slot).Used := True;
         Sessions (Slot).First_Seen_Ms := Now_Ms;
      end if;
      Copy_Bounded (Sessions (Slot).Name, Sessions (Slot).Name_Len, Peer_Name);
      Copy_Bounded (Sessions (Slot).FP_Hex, Sessions (Slot).FP_Len, Peer_FP_Hex);
      Copy_Bounded (Sessions (Slot).Auth, Sessions (Slot).Auth_Len, Auth_Kind);
      Sessions (Slot).Domain_Word := Dom_W;
      Sessions (Slot).Scopes := Approved_Scopes;
      Sessions (Slot).Last_Seen_Ms := Now_Ms;
      Sessions (Slot).Requests := Sessions (Slot).Requests + 1;
   end Touch_Session;

   function To_Lower_Char (C : Character) return Character is
     (if C in 'A' .. 'Z' then Character'Val (Character'Pos (C) + 32) else C);

   function Same_FP (A, B : String) return Boolean is
   begin
      if A'Length /= B'Length or else A'Length = 0 then
         return False;
      end if;
      for I in 0 .. A'Length - 1 loop
         if To_Lower_Char (A (A'First + I)) /= To_Lower_Char (B (B'First + I)) then
            return False;
         end if;
      end loop;
      return True;
   end Same_FP;

   function Is_FP_Revoked (FP_Hex : String) return Boolean is
      N : constant Natural := Natural'Min (FP_Hex'Length, 16);
   begin
      if N = 0 then
         return False;
      end if;
      for I in Revoked_FPs'Range loop
         if Revoked_FPs (I).Used
           and then Revoked_FPs (I).FP_Len = N
           and then Same_FP
             (Revoked_FPs (I).FP_Hex (1 .. N),
              FP_Hex (FP_Hex'First .. FP_Hex'First + N - 1))
         then
            return True;
         end if;
      end loop;
      return False;
   end Is_FP_Revoked;

   procedure Revoke_Session
     (FP_Hex       : String;
      Bound_Domain : out Unsigned_64;
      Found        : out Boolean)
   is
      N : constant Natural := Natural'Min (FP_Hex'Length, 16);
   begin
      Bound_Domain := 0;
      Found := False;
      if N = 0 then
         return;
      end if;
      declare
         Key : constant String := FP_Hex (FP_Hex'First .. FP_Hex'First + N - 1);
      begin
         if not Is_FP_Revoked (Key) then
            declare
               Slot : constant Positive := Next_Rev_Idx;
            begin
               Next_Rev_Idx := (if Next_Rev_Idx = Max_Revoked_FPs then 1 else Next_Rev_Idx + 1);
               Revoked_FPs (Slot).Used := True;
               Copy_Bounded (Revoked_FPs (Slot).FP_Hex, Revoked_FPs (Slot).FP_Len, Key);
            end;
         end if;
         for I in Sessions'Range loop
            if Sessions (I).Used
              and then Sessions (I).FP_Len = N
              and then Same_FP (Sessions (I).FP_Hex (1 .. N), Key)
            then
               Sessions (I).Revoked := True;
               Bound_Domain := Sessions (I).Domain_Word;
               Found := True;
            end if;
         end loop;
      end;
   end Revoke_Session;

   procedure Record_Activity
     (Actor       : String;
      Auth_Kind   : String;
      Domain_Word : Unsigned_64;
      Action      : String;
      Target      : String;
      Outcome     : String)
   is
      Next_H : constant Positive := (if Activity_Head = Max_Activity then 1 else Activity_Head + 1);
   begin
      Activity_Head := Next_H;
      if Activity_Count < Max_Activity then
         Activity_Count := Activity_Count + 1;
      end if;
      Activity_Ring (Next_H) := (others => <>);
      Activity_Ring (Next_H).Used := True;
      Activity_Ring (Next_H).Time_Ms := CuBit.Monotonic.Milliseconds;
      Activity_Ring (Next_H).Domain_Word := Domain_Word;
      Copy_Bounded (Activity_Ring (Next_H).Actor, Activity_Ring (Next_H).Actor_Len, Actor);
      Copy_Bounded (Activity_Ring (Next_H).Auth, Activity_Ring (Next_H).Auth_Len, Auth_Kind);
      Copy_Bounded (Activity_Ring (Next_H).Action, Activity_Ring (Next_H).Action_Len, Action);
      Copy_Bounded (Activity_Ring (Next_H).Target, Activity_Ring (Next_H).Target_Len, Target);
      Copy_Bounded (Activity_Ring (Next_H).Outcome, Activity_Ring (Next_H).Outcome_Len, Outcome);

      --  Durable audit persistence into logstore.svc (survives ring wrap / restarts)
      declare
         A : Activity_Record renames Activity_Ring (Next_H);
      begin
         Remote_Log.Note
           ("bridge.audit: " & A.Outcome (1 .. A.Outcome_Len) &
            " actor=" & A.Actor (1 .. A.Actor_Len) &
            " action=" & A.Action (1 .. A.Action_Len) &
            " target=" & A.Target (1 .. A.Target_Len));
      end;
   end Record_Activity;

   procedure Ensure_Loan is
      OK : Boolean;
   begin
      if not Loan_Init then
         ML.Create_Mapped (1, Loan, OK);
         Loan_Init := OK;
      end if;
   end Ensure_Loan;

   function Hex_Digit (V : Unsigned_8) return Character is
      H : constant String (1 .. 16) := "0123456789abcdef";
   begin
      return H (Natural (V and 16#0F#) + 1);
   end Hex_Digit;

   procedure Append_Text (Buf : in out String; Len : in out Natural; S : String) is
      Room : constant Natural := (if Len < Buf'Length then Buf'Length - Len else 0);
      Take : constant Natural := Natural'Min (S'Length, Room);
   begin
      if Take > 0 then
         Buf (Buf'First + Len .. Buf'First + Len + Take - 1) :=
           S (S'First .. S'First + Take - 1);
         Len := Len + Take;
      end if;
   end Append_Text;

   procedure Append_JSON_String (Buf : in out String; Len : in out Natural; S : String) is
   begin
      Append_Text (Buf, Len, """");
      for C of S loop
         case C is
            when '"' => Append_Text (Buf, Len, "\""");
            when '\' => Append_Text (Buf, Len, "\\");
            when ASCII.LF => Append_Text (Buf, Len, "\n");
            when ASCII.CR => Append_Text (Buf, Len, "\r");
            when ASCII.HT => Append_Text (Buf, Len, "\t");
            when others =>
               if Character'Pos (C) in 32 .. 126 then
                  Append_Text (Buf, Len, [1 => C]);
               else
                  declare
                     B : constant Unsigned_8 := Unsigned_8 (Character'Pos (C));
                  begin
                     Append_Text (Buf, Len, "\u00" &
                                  Hex_Digit (Shift_Right (B, 4)) & Hex_Digit (B));
                  end;
               end if;
         end case;
      end loop;
      Append_Text (Buf, Len, """");
   end Append_JSON_String;

   procedure Append_U64 (Buf : in out String; Len : in out Natural; V : Unsigned_64) is
      Img : constant String := Unsigned_64'Image (V);
   begin
      if Img'Length > 0 and then Img (Img'First) = ' ' then
         Append_Text (Buf, Len, Img (Img'First + 1 .. Img'Last));
      else
         Append_Text (Buf, Len, Img);
      end if;
   end Append_U64;

   procedure Append_Hex64 (Buf : in out String; Len : in out Natural; V : Unsigned_64) is
      Out_S : String (1 .. 18) := "0x0000000000000000";
      Cur   : Unsigned_64 := V;
   begin
      for I in reverse 3 .. 18 loop
         Out_S (I) := Hex_Digit (Unsigned_8 (Cur and 16#0F#));
         Cur := Shift_Right (Cur, 4);
      end loop;
      Append_Text (Buf, Len, Out_S);
   end Append_Hex64;

   procedure Append_Color_Hex (Buf : in out String; Len : in out Natural; RGB : Unsigned_32) is
      C : constant Unsigned_32 := (if RGB /= 0 then RGB else 16#2E7180#);
      S : String (1 .. 7) := "#000000";
   begin
      S (2) := Hex_Digit (Unsigned_8 (Shift_Right (C, 20) and 16#0F#));
      S (3) := Hex_Digit (Unsigned_8 (Shift_Right (C, 16) and 16#0F#));
      S (4) := Hex_Digit (Unsigned_8 (Shift_Right (C, 12) and 16#0F#));
      S (5) := Hex_Digit (Unsigned_8 (Shift_Right (C, 8) and 16#0F#));
      S (6) := Hex_Digit (Unsigned_8 (Shift_Right (C, 4) and 16#0F#));
      S (7) := Hex_Digit (Unsigned_8 (C and 16#0F#));
      Append_JSON_String (Buf, Len, S);
   end Append_Color_Hex;

   function Read_LE_U32 (Arr : Storage_Array; At_Off : Natural) return Unsigned_32 is
     (Unsigned_32 (Arr (Storage_Offset (At_Off + 1)))
      or Shift_Left (Unsigned_32 (Arr (Storage_Offset (At_Off + 2))), 8)
      or Shift_Left (Unsigned_32 (Arr (Storage_Offset (At_Off + 3))), 16)
      or Shift_Left (Unsigned_32 (Arr (Storage_Offset (At_Off + 4))), 24));

   function Read_LE_U64 (Arr : Storage_Array; At_Off : Natural) return Unsigned_64 is
     (Unsigned_64 (Read_LE_U32 (Arr, At_Off))
      or Shift_Left (Unsigned_64 (Read_LE_U32 (Arr, At_Off + 4)), 32));

   function State_Name (Code : Unsigned_8) return String is
     (case Code is
         when 0      => "unused",
         when 1      => "ready",
         when 2      => "running",
         when 3      => "blocked",
         when 4      => "exiting",
         when 5      => "suspended",
         when others => "other");

   function Class_Name (Code : Unsigned_8) return String is
     (case Code is
         when 0      => "realtime",
         when 1      => "interactive",
         when 2      => "normal",
         when 3      => "background",
         when others => "normal");

   function Principal_Name (Code : Unsigned_8) return String is
     (case Code is
         when 0      => "system",
         when 1      => "owner",
         when 2      => "admin",
         when 3      => "user",
         when 4      => "agent",
         when 5      => "guest",
         when others => "user");

   function Auth_Name (Code : Unsigned_8) return String is
     (case Code is
         when 0      => "none",
         when 1      => "password",
         when 2      => "hwkey",
         when 3      => "mfa",
         when others => "none");

   function Domain_In_Visible_Set (Dom : Unsigned_64) return Boolean is
   begin
      for I in 1 .. Visible_Zone_Count loop
         if Visible_Zones (I) = Dom then
            return True;
         end if;
      end loop;
      return False;
   end Domain_In_Visible_Set;

   procedure Build_Topology_JSON
     (Peer_Name       : String;
      Peer_FP_Hex     : String;
      Agent_Domain    : DI.Domain_Identity;
      Approved_Scopes : Remote_Consent.Scope_Mask;
      Active_Grants   : W.Grant_Set;
      Visibility      : BP.Visibility_Mode;
      Auth_Kind       : String;
      Buf             : out String;
      Len             : out Natural)
   is
      First       : Boolean;
      Viewer_Dom  : constant Unsigned_64 :=
        (if DI."=" (Agent_Domain, DI.No_Domain) then 0 else DI.To_Word (Agent_Domain));
      Can_Up      : constant Boolean := Remote_Consent.Upgrades_Allowed (Approved_Scopes);
      Can_Mut_Z   : constant Boolean := Can_Up and then Startup.Domain_Control.Present;
      Can_Adhoc   : constant Boolean :=
        Active_Grants (W.Files) and then Active_Grants (W.Builds) and then Can_Up;
   begin
      Buf := [others => ' '];
      Len := 0;
      Visible_Zone_Count := 0;
      Ensure_Loan;

      Append_Text (Buf, Len, "{""uptime_ms"":");
      Append_U64 (Buf, Len, CuBit.Monotonic.Milliseconds);
      Append_Text (Buf, Len, ",""desktop_online"":");
      Append_Text (Buf, Len, (if Startup.Desktop.Present then "true" else "false"));
      Append_Text (Buf, Len, ",""domain_control"":");
      Append_Text (Buf, Len, (if Startup.Domain_Control.Present then "true" else "false"));
      Append_Text (Buf, Len, ",""capture_available"":");
      Append_Text (Buf, Len, (if Remote_Capture.Available then "true" else "false"));

      --  Caller Trust-Domain-bounded capability envelope (no role silos)
      Append_Text (Buf, Len, ",""viewer"":{""peer"":");
      Append_JSON_String (Buf, Len, Peer_Name);
      Append_Text (Buf, Len, ",""fp"":");
      Append_JSON_String (Buf, Len, Peer_FP_Hex);
      Append_Text (Buf, Len, ",""auth"":");
      Append_JSON_String (Buf, Len, Auth_Kind);
      Append_Text (Buf, Len, ",""visibility"":");
      Append_JSON_String (Buf, Len, (if Visibility = BP.Vis_Host_All then "host" else "zone"));
      Append_Text (Buf, Len, ",""domain"":""");
      if Viewer_Dom = 0 then
         Append_Text (Buf, Len, "0x0");
      else
         Append_Hex64 (Buf, Len, Viewer_Dom);
      end if;
      Append_Text (Buf, Len, """,""can_observe"":");
      Append_Text (Buf, Len, (if Active_Grants (W.Diagnose) then "true" else "false"));
      Append_Text (Buf, Len, ",""can_files"":");
      Append_Text (Buf, Len, (if Active_Grants (W.Files) then "true" else "false"));
      Append_Text (Buf, Len, ",""can_builds"":");
      Append_Text (Buf, Len, (if Active_Grants (W.Builds) then "true" else "false"));
      Append_Text (Buf, Len, ",""can_capture"":");
      Append_Text (Buf, Len, (if Active_Grants (W.Capture) then "true" else "false"));
      Append_Text (Buf, Len, ",""can_mutate_zones"":");
      Append_Text (Buf, Len, (if Can_Mut_Z then "true" else "false"));
      Append_Text (Buf, Len, ",""can_deploy"":");
      Append_Text (Buf, Len, (if Can_Up then "true" else "false"));
      Append_Text (Buf, Len, ",""can_adhoc_dev"":");
      Append_Text (Buf, Len, (if Can_Adhoc then "true" else "false"));
      Append_Text (Buf, Len, "}");

      --  Active remote peer metadata
      Append_Text (Buf, Len, ",""peer"":{""name"":");
      Append_JSON_String (Buf, Len, Peer_Name);
      Append_Text (Buf, Len, ",""fp"":");
      Append_JSON_String (Buf, Len, Peer_FP_Hex);
      Append_Text (Buf, Len, ",""auth"":");
      Append_JSON_String (Buf, Len, Auth_Kind);
      Append_Text (Buf, Len, ",""domain"":""");
      if DI."=" (Agent_Domain, DI.No_Domain) then
         Append_Text (Buf, Len, "0x0");
      else
         Append_Hex64 (Buf, Len, DI.To_Word (Agent_Domain));
      end if;
      Append_Text (Buf, Len, """,""scopes"":");
      Append_U64 (Buf, Len, Unsigned_64 (Approved_Scopes));
      Append_Text (Buf, Len, "}");

      --  Listening addresses
      Append_Text (Buf, Len, ",""addresses"":[");
      for I in 1 .. Remote_Transport.Listening loop
         if I > 1 then
            Append_Text (Buf, Len, ",");
         end if;
         Append_JSON_String (Buf, Len, Remote_Transport.Address (I));
      end loop;
      Append_Text (Buf, Len, "]");

      --  Live Trust Domains from procmgr (DCA.Op_Domain_List)
      Append_Text (Buf, Len, ",""zones"":[");
      if Loan_Init and then Startup.Process_Observer.Present
        and then CuBit.Handles.Valid (Startup.Process_Observer.Value)
      then
         declare
            Msg : Message := NULL_MESSAGE;
            Tag : MessageTag;
         begin
            Msg.tag := (label => DCA.Op_Domain_List, length => 0,
                        protocol => 0, ipc => <>, reserved => 0);
            Tag := ML.Call_Lending
              (Startup.Process_Observer.Value, Msg, Loan, Writable => True,
               Deadline => Deadline_After (1_500));
            if Tag /= NULL_TAG and then Tag.label = DCA.Reply_Broker_OK then
               declare
                  Count   : constant Natural := Natural'Min (Natural (Msg.words (0)), Max_Zones);
                  Entries : array (1 .. Max_Zones) of DCA.Trust_Map_Entry
                    with Import, Address => Loan.Base;
               begin
                  for I in 1 .. Count loop
                     Zone_Snap (I) := Entries (I);
                  end loop;

                  First := True;
                  for I in 1 .. Count loop
                     declare
                        E       : DCA.Trust_Map_Entry renames Zone_Snap (I);
                        Is_Sys  : constant Boolean :=
                          DI."=" (DI.From_Word (E.Domain_Word), DI.System_Domain);
                        LLen    : constant Natural :=
                          Natural'Min (Natural (E.Label_Len), DCA.Max_Label_Bytes);
                        Lbl     : String (1 .. LLen);
                        Auth_OK : Boolean := False;
                        ASnap   : DCA.Authority_Snapshot;
                     begin
                        if not BP.Zone_Visible (Visibility, Viewer_Dom, E.Domain_Word, E.Parent_Word, Is_Sys) then
                           goto Next_Zone;
                        end if;
                        if Visible_Zone_Count < Max_Zones then
                           Visible_Zone_Count := Visible_Zone_Count + 1;
                           Visible_Zones (Visible_Zone_Count) := E.Domain_Word;
                        end if;
                        for J in 1 .. LLen loop
                           Lbl (J) := E.Label (J);
                        end loop;

                        --  Query procmgr's 5-W Effective Authority for real capability wires.
                        declare
                           Enc  : constant DCA.Encoded_Control :=
                             DCA.Encode_Authority_Query
                               ((Target_PID    => 0,
                                 Target_Domain => DI.From_Word (E.Domain_Word)));
                           AMsg : Message := DCI.To_Message (Enc);
                           ATag : MessageTag;
                        begin
                           ATag := ML.Call_Lending
                             (Startup.Process_Observer.Value, AMsg, Loan, Writable => True,
                              Deadline => Deadline_After (1_000));
                           if ATag /= NULL_TAG and then ATag.label = DCA.Reply_Broker_OK then
                              declare
                                 Raw_A : DCA.Authority_Snapshot with Import, Address => Loan.Base;
                              begin
                                 ASnap := Raw_A;
                                 Auth_OK := True;
                              end;
                           end if;
                        end;

                        if not First then
                           Append_Text (Buf, Len, ",");
                        end if;
                        First := False;
                        Append_Text (Buf, Len, "{""id"":""");
                        Append_Hex64 (Buf, Len, E.Domain_Word);
                        Append_Text (Buf, Len, """,""parent"":""");
                        Append_Hex64 (Buf, Len, E.Parent_Word);
                        Append_Text (Buf, Len, """,""label"":");
                        Append_JSON_String (Buf, Len, Lbl);
                        Append_Text (Buf, Len, ",""color"":");
                        Append_Color_Hex (Buf, Len, E.Accent_RGB);
                        Append_Text (Buf, Len, ",""rank"":");
                        Append_U64 (Buf, Len, Unsigned_64 (E.Rank));
                        Append_Text (Buf, Len, ",""depth"":");
                        Append_U64 (Buf, Len, Unsigned_64 (E.Depth));
                        Append_Text (Buf, Len, ",""processes"":");
                        Append_U64 (Buf, Len, Unsigned_64 (E.Process_Count));
                        Append_Text (Buf, Len, ",""active"":");
                        Append_Text (Buf, Len, (if (E.Flags and DCA.TM_Flag_Active) /= 0 then "true" else "false"));
                        Append_Text (Buf, Len, ",""frozen"":");
                        Append_Text (Buf, Len, (if (E.Flags and DCA.TM_Flag_Frozen) /= 0 then "true" else "false"));
                        Append_Text (Buf, Len, ",""shielded"":");
                        Append_Text (Buf, Len, (if (E.Flags and DCA.TM_Flag_Shielded) /= 0 then "true" else "false"));
                        Append_Text (Buf, Len, ",""allow_net"":");
                        Append_Text (Buf, Len, (if (E.Flags and DCA.TM_Flag_Allow_Net) /= 0 then "true" else "false"));
                        Append_Text (Buf, Len, ",""allow_lan"":");
                        Append_Text (Buf, Len, (if (E.Flags and DCA.TM_Flag_Allow_LAN) /= 0 then "true" else "false"));
                        Append_Text (Buf, Len, ",""allow_desktop"":");
                        Append_Text (Buf, Len, (if (E.Flags and DCA.TM_Flag_Allow_Desktop) /= 0 then "true" else "false"));

                        if Auth_OK then
                           declare
                              SRLen : constant Natural :=
                                Natural'Min (Natural (ASnap.Storage_Root_Len), DCA.Max_Storage_Root_Bytes);
                              FSLen : constant Natural :=
                                Natural'Min (Natural (ASnap.FS_Summary_Len), DCA.Max_FS_Summary_Bytes);
                              BLen  : constant Natural :=
                                Natural'Min (Natural (ASnap.Basis_Len), DCA.Max_Basis_Bytes);
                              SR    : String (1 .. SRLen);
                              FSum  : String (1 .. FSLen);
                              Bas   : String (1 .. BLen);
                              F     : constant DCA.Authority_Flags := ASnap.Flags;
                              RM    : constant Unsigned_32 := ASnap.Allowed_Roles_Mask;
                           begin
                              for K in 1 .. SRLen loop SR (K) := ASnap.Storage_Root (K); end loop;
                              for K in 1 .. FSLen loop FSum (K) := ASnap.FS_Summary (K); end loop;
                              for K in 1 .. BLen  loop Bas (K) := ASnap.Basis (K); end loop;

                              Append_Text (Buf, Len, ",""principal"":");
                              Append_JSON_String (Buf, Len, Principal_Name (ASnap.Principal_Kind));
                              Append_Text (Buf, Len, ",""auth_level"":");
                              Append_JSON_String (Buf, Len, Auth_Name (ASnap.Auth_Level));
                              Append_Text (Buf, Len, ",""storage_root"":");
                              Append_JSON_String (Buf, Len, SR);
                              Append_Text (Buf, Len, ",""fs_summary"":");
                              Append_JSON_String (Buf, Len, FSum);
                              Append_Text (Buf, Len, ",""basis"":");
                              Append_JSON_String (Buf, Len, Bas);
                              Append_Text (Buf, Len, ",""allow_dns"":");
                              Append_Text (Buf, Len, (if (F and DCA.Auth_Flag_Allow_DNS) /= 0 then "true" else "false"));
                              Append_Text (Buf, Len, ",""allow_write"":");
                              Append_Text (Buf, Len, (if (F and DCA.Auth_Flag_Allow_Write) /= 0 then "true" else "false"));
                              Append_Text (Buf, Len, ",""system_ro"":");
                              Append_Text (Buf, Len, (if (F and DCA.Auth_Flag_System_RO) /= 0 then "true" else "false"));
                              Append_Text (Buf, Len, ",""ephemeral"":");
                              Append_Text (Buf, Len, (if (F and DCA.Auth_Flag_Ephemeral) /= 0 then "true" else "false"));
                              Append_Text (Buf, Len, ",""require_hw"":");
                              Append_Text (Buf, Len, (if (F and DCA.Auth_Flag_Require_HW) /= 0 then "true" else "false"));
                              Append_Text (Buf, Len, ",""allow_debug"":");
                              Append_Text (Buf, Len, (if (F and DCA.Auth_Flag_Allow_Debug) /= 0 then "true" else "false"));
                              Append_Text (Buf, Len, ",""is_system"":");
                              Append_Text (Buf, Len, (if (F and DCA.Auth_Flag_Is_System) /= 0 then "true" else "false"));
                              Append_Text (Buf, Len, ",""max_connections"":");
                              Append_U64 (Buf, Len, Unsigned_64 (ASnap.Max_Connections));
                              Append_Text (Buf, Len, ",""listen_first"":");
                              Append_U64 (Buf, Len, Unsigned_64 (ASnap.Listen_Port_First));
                              Append_Text (Buf, Len, ",""listen_last"":");
                              Append_U64 (Buf, Len, Unsigned_64 (ASnap.Listen_Port_Last));
                              Append_Text (Buf, Len, ",""subdomain_budget"":");
                              Append_U64 (Buf, Len, Unsigned_64 (ASnap.Subdomain_Budget));
                              Append_Text (Buf, Len, ",""fs_scopes"":");
                              Append_U64 (Buf, Len, Unsigned_64 (ASnap.FS_Scope_Count));
                              Append_Text (Buf, Len, ",""net_scopes"":");
                              Append_U64 (Buf, Len, Unsigned_64 (ASnap.Net_Scope_Count));
                              Append_Text (Buf, Len, ",""roles"":{""desktop"":");
                              Append_Text (Buf, Len, (if (RM and DCA.Role_Bit_Desktop) /= 0 then "true" else "false"));
                              Append_Text (Buf, Len, ",""filesystem"":");
                              Append_Text (Buf, Len, (if (RM and DCA.Role_Bit_Filesystem) /= 0 then "true" else "false"));
                              Append_Text (Buf, Len, ",""netstack"":");
                              Append_Text (Buf, Len, (if (RM and DCA.Role_Bit_Netstack) /= 0 then "true" else "false"));
                              Append_Text (Buf, Len, ",""mixer"":");
                              Append_Text (Buf, Len, (if (RM and DCA.Role_Bit_Mixer) /= 0 then "true" else "false"));
                              Append_Text (Buf, Len, ",""config"":");
                              Append_Text (Buf, Len, (if (RM and DCA.Role_Bit_Config) /= 0 then "true" else "false"));
                              Append_Text (Buf, Len, ",""secrets"":");
                              Append_Text (Buf, Len, (if (RM and DCA.Role_Bit_Secrets) /= 0 then "true" else "false"));
                              Append_Text (Buf, Len, ",""printer"":");
                              Append_Text (Buf, Len, (if (RM and DCA.Role_Bit_Printer) /= 0 then "true" else "false"));
                              Append_Text (Buf, Len, ",""debug"":");
                              Append_Text (Buf, Len, (if (RM and DCA.Role_Bit_Debug) /= 0 then "true" else "false"));
                              Append_Text (Buf, Len, "}");
                           end;
                        end if;
                        Append_Text (Buf, Len, "}");
                        <<Next_Zone>>
                     end;
                  end loop;
               end;
            end if;
         end;
      end if;
      Append_Text (Buf, Len, "]");

      --  Live processes from procmgr (CuBit.Process_Observer.List_Label)
      Append_Text (Buf, Len, ",""processes"":[");
      First := True;
      if Loan_Init and then Startup.Process_Observer.Present
        and then CuBit.Handles.Valid (Startup.Process_Observer.Value)
      then
         declare
            Cursor : Unsigned_64 := 0;
            Total  : Unsigned_64 := 1;
            Pages  : Natural := 0;
         begin
            while Cursor < Total and then Pages < 8 loop
               Pages := Pages + 1;
               declare
                  Msg : Message := NULL_MESSAGE;
                  Tag : MessageTag;
               begin
                  Msg.tag := (label => PO.List_Label, length => PO.Paged_Request_Words,
                              protocol => 0, ipc => <>, reserved => 0);
                  Msg.words := [0 => 0, 1 => Cursor, 2 => 0, 3 => 0];
                  Tag := ML.Call_Lending
                    (Startup.Process_Observer.Value, Msg, Loan, Writable => True,
                     Deadline => Deadline_After (1_500));
                  exit when Tag = NULL_TAG
                    or else Tag.label /= Unsigned_32 (PO.Status'Enum_Rep (PO.OK));
                  declare
                     Written : constant Natural :=
                       Natural (Unsigned_64'Min (Msg.words (1), Unsigned_64 (PO.Page_Records)));
                     Raw     : Storage_Array (1 .. PO.Page_Bytes)
                       with Import, Address => Loan.Base;
                  begin
                     Total := Msg.words (2);
                     exit when Written = 0;
                     --  Copy page out of Loan before calling Op_Domain_Authority per process.
                     for R in 0 .. Written - 1 loop
                        declare
                           Off  : constant Natural := R * PO.Record_Bytes;
                           PE   : Proc_Entry renames Proc_Page_Snap (R + 1);
                           NLen : constant Natural :=
                             Natural'Min (Natural (Raw (Storage_Offset (Off + PO.Name_Length_Offset + 1))), PO.Name_Bytes);
                           ILen : constant Natural :=
                             Natural'Min (Natural (Raw (Storage_Offset (Off + PO.Identity_Length_Offset + 1))), PO.Identity_Bytes);
                        begin
                           PE.Pid        := Read_LE_U64 (Raw, Off + PO.Pid_Offset);
                           PE.Launcher   := Read_LE_U64 (Raw, Off + PO.Launcher_Offset);
                           PE.State      := Unsigned_8 (Raw (Storage_Offset (Off + PO.State_Offset + 1)));
                           PE.CPU        := Unsigned_8 (Raw (Storage_Offset (Off + PO.CPU_Offset + 1)));
                           PE.Class      := Unsigned_8 (Raw (Storage_Offset (Off + PO.Class_Offset + 1)));
                           PE.Frames     := Read_LE_U32 (Raw, Off + PO.Frames_Offset);
                           PE.Started_Ms := Read_LE_U64 (Raw, Off + PO.Started_Offset);
                           PE.Domain     := Read_LE_U64 (Raw, Off + PO.Domain_Offset);
                           PE.Name_Len   := NLen;
                           PE.Ident_Len  := ILen;
                           for K in 1 .. NLen loop
                              PE.Name (K) := Character'Val (Unsigned_8 (Raw (Storage_Offset (Off + PO.Name_Offset + K))));
                           end loop;
                           for K in 1 .. ILen loop
                              PE.Identity (K) := Character'Val (Unsigned_8 (Raw (Storage_Offset (Off + PO.Identity_Offset + K))));
                           end loop;
                        end;
                     end loop;

                     for R in 1 .. Written loop
                        declare
                           PE      : Proc_Entry renames Proc_Page_Snap (R);
                           Name    : constant String := PE.Name (1 .. PE.Name_Len);
                           Iden    : constant String := PE.Identity (1 .. PE.Ident_Len);
                           Is_Idle : constant Boolean :=
                             Name = "Idle" or else Name = "Reaper";
                           Auth_OK : Boolean := False;
                           PSnap   : DCA.Authority_Snapshot;
                        begin
                           if not BP.Process_Visible
                                (Visibility, Viewer_Dom, PE.Domain,
                                 Domain_In_Visible_Set (PE.Domain),
                                 DI."=" (DI.From_Word (PE.Domain), DI.System_Domain))
                           then
                              goto Next_Proc;
                           end if;
                           if not Is_Idle then
                              declare
                                 Enc  : constant DCA.Encoded_Control :=
                                   DCA.Encode_Authority_Query
                                     ((Target_PID    => PE.Pid,
                                       Target_Domain => DI.No_Domain));
                                 AMsg : Message := DCI.To_Message (Enc);
                                 ATag : MessageTag;
                              begin
                                 ATag := ML.Call_Lending
                                   (Startup.Process_Observer.Value, AMsg, Loan, Writable => True,
                                    Deadline => Deadline_After (500));
                                 if ATag /= NULL_TAG and then ATag.label = DCA.Reply_Broker_OK then
                                    declare
                                       Raw_A : DCA.Authority_Snapshot with Import, Address => Loan.Base;
                                    begin
                                       PSnap := Raw_A;
                                       Auth_OK := True;
                                    end;
                                 end if;
                              end;
                           end if;

                           if not First then
                              Append_Text (Buf, Len, ",");
                           end if;
                           First := False;
                           Append_Text (Buf, Len, "{""pid"":""");
                           Append_Hex64 (Buf, Len, PE.Pid);
                           Append_Text (Buf, Len, """,""launcher"":""");
                           Append_Hex64 (Buf, Len, PE.Launcher);
                           Append_Text (Buf, Len, """,""state"":");
                           Append_JSON_String (Buf, Len, State_Name (PE.State));
                           Append_Text (Buf, Len, ",""cpu"":");
                           Append_U64 (Buf, Len, Unsigned_64 (PE.CPU));
                           Append_Text (Buf, Len, ",""class"":");
                           Append_JSON_String (Buf, Len, Class_Name (PE.Class));
                           Append_Text (Buf, Len, ",""frames"":");
                           Append_U64 (Buf, Len, Unsigned_64 (PE.Frames));
                           Append_Text (Buf, Len, ",""started_ms"":");
                           Append_U64 (Buf, Len, PE.Started_Ms);
                           Append_Text (Buf, Len, ",""name"":");
                           Append_JSON_String (Buf, Len, Name);
                           Append_Text (Buf, Len, ",""identity"":");
                           Append_JSON_String (Buf, Len, Iden);
                           Append_Text (Buf, Len, ",""domain"":""");
                           Append_Hex64 (Buf, Len, PE.Domain);
                           Append_Text (Buf, Len, """");
                           if Auth_OK then
                              declare
                                 FSLen : constant Natural :=
                                   Natural'Min (Natural (PSnap.FS_Summary_Len), DCA.Max_FS_Summary_Bytes);
                                 NSLen : constant Natural :=
                                   Natural'Min (Natural (PSnap.Net_Summary_Len), DCA.Max_Net_Summary_Bytes);
                                 FSum  : String (1 .. FSLen);
                                 NSum  : String (1 .. NSLen);
                              begin
                                 for K in 1 .. FSLen loop FSum (K) := PSnap.FS_Summary (K); end loop;
                                 for K in 1 .. NSLen loop NSum (K) := PSnap.Net_Summary (K); end loop;
                                 Append_Text (Buf, Len, ",""fs_scopes"":");
                                 Append_U64 (Buf, Len, Unsigned_64 (PSnap.FS_Scope_Count));
                                 Append_Text (Buf, Len, ",""net_scopes"":");
                                 Append_U64 (Buf, Len, Unsigned_64 (PSnap.Net_Scope_Count));
                                 Append_Text (Buf, Len, ",""fs_summary"":");
                                 Append_JSON_String (Buf, Len, FSum);
                                 Append_Text (Buf, Len, ",""net_summary"":");
                                 Append_JSON_String (Buf, Len, NSum);
                              end;
                           end if;
                           Append_Text (Buf, Len, "}");
                           <<Next_Proc>>
                        end;
                     end loop;
                     Cursor := Cursor + Unsigned_64 (Written);
                  end;
               end;
            end loop;
         end;
      end if;

      --  Active remote users & operator sessions (filtered by Visibility)
      Append_Text (Buf, Len, "],""sessions"":[");
      First := True;
      for I in Sessions'Range loop
         if Sessions (I).Used
           and then BP.Session_Visible
             (Visibility, Peer_FP_Hex, Sessions (I).FP_Hex (1 .. Sessions (I).FP_Len))
         then
            if not First then
               Append_Text (Buf, Len, ",");
            end if;
            First := False;
            Append_Text (Buf, Len, "{""name"":");
            Append_JSON_String (Buf, Len, Sessions (I).Name (1 .. Sessions (I).Name_Len));
            Append_Text (Buf, Len, ",""fp"":");
            Append_JSON_String (Buf, Len, Sessions (I).FP_Hex (1 .. Sessions (I).FP_Len));
            Append_Text (Buf, Len, ",""auth"":");
            Append_JSON_String (Buf, Len, Sessions (I).Auth (1 .. Sessions (I).Auth_Len));
            Append_Text (Buf, Len, ",""revoked"":");
            Append_Text (Buf, Len, (if Sessions (I).Revoked then "true" else "false"));
            Append_Text (Buf, Len, ",""domain"":""");
            if Sessions (I).Domain_Word = 0 then
               Append_Text (Buf, Len, "0x0");
            else
               Append_Hex64 (Buf, Len, Sessions (I).Domain_Word);
            end if;
            Append_Text (Buf, Len, """,""scopes"":");
            Append_U64 (Buf, Len, Unsigned_64 (Sessions (I).Scopes));
            Append_Text (Buf, Len, ",""first_seen_ms"":");
            Append_U64 (Buf, Len, Sessions (I).First_Seen_Ms);
            Append_Text (Buf, Len, ",""last_seen_ms"":");
            Append_U64 (Buf, Len, Sessions (I).Last_Seen_Ms);
            Append_Text (Buf, Len, ",""requests"":");
            Append_U64 (Buf, Len, Sessions (I).Requests);
            Append_Text (Buf, Len, "}");
         end if;
      end loop;

      --  Recent Bridge audit & activity events (newest first, filtered by Visibility)
      Append_Text (Buf, Len, "],""activity"":[");
      First := True;
      if Activity_Count > 0 and then Activity_Head > 0 then
         declare
            Idx : Natural := Activity_Head;
         begin
            for Step in 1 .. Activity_Count loop
               if Activity_Ring (Idx).Used
                 and then BP.Activity_Visible
                   (Visibility, Viewer_Dom, Activity_Ring (Idx).Domain_Word,
                    Peer_Name, Activity_Ring (Idx).Actor (1 .. Activity_Ring (Idx).Actor_Len))
               then
                  declare
                     A : Activity_Record renames Activity_Ring (Idx);
                  begin
                     if not First then
                        Append_Text (Buf, Len, ",");
                     end if;
                     First := False;
                     Append_Text (Buf, Len, "{""time_ms"":");
                     Append_U64 (Buf, Len, A.Time_Ms);
                     Append_Text (Buf, Len, ",""actor"":");
                     Append_JSON_String (Buf, Len, A.Actor (1 .. A.Actor_Len));
                     Append_Text (Buf, Len, ",""auth"":");
                     Append_JSON_String (Buf, Len, A.Auth (1 .. A.Auth_Len));
                     Append_Text (Buf, Len, ",""domain"":""");
                     if A.Domain_Word = 0 then
                        Append_Text (Buf, Len, "0x0");
                     else
                        Append_Hex64 (Buf, Len, A.Domain_Word);
                     end if;
                     Append_Text (Buf, Len, """,""action"":");
                     Append_JSON_String (Buf, Len, A.Action (1 .. A.Action_Len));
                     Append_Text (Buf, Len, ",""target"":");
                     Append_JSON_String (Buf, Len, A.Target (1 .. A.Target_Len));
                     Append_Text (Buf, Len, ",""outcome"":");
                     Append_JSON_String (Buf, Len, A.Outcome (1 .. A.Outcome_Len));
                     Append_Text (Buf, Len, "}");
                  end;
               end if;
               Idx := (if Idx = 1 then Max_Activity else Idx - 1);
            end loop;
         end;
      end if;
      --  Supervised declarative workloads (filtered by Bridge_Policy Visibility)
      Append_Text (Buf, Len, "],""workloads"":[");
      Bridge_Workloads.Append_Workloads_JSON (Buf, Len, Visibility, Viewer_Dom);
      Append_Text (Buf, Len, "]");
      --  Live netstack.svc sockets & host CPU/RAM telemetry (BRIDGE-002 M3)
      Bridge_Telemetry.Append_Telemetry_And_Sockets_JSON (Buf, Len, Visibility, Viewer_Dom);
      Append_Text (Buf, Len, "}");
   end Build_Topology_JSON;

   procedure Control_Zone
     (Op          : Unsigned_32;
      Domain_Word : Unsigned_64;
      OK          : out Boolean)
   is
      Target : constant DI.Domain_Identity := DI.From_Word (Domain_Word);
      Msg    : Message;
      Tag    : MessageTag;
   begin
      OK := False;
      if not Startup.Domain_Control.Present
        or else DI."=" (Target, DI.No_Domain)
        or else DI."=" (Target, DI.System_Domain)
      then
         return;
      end if;
      if Op not in DCA.Op_Domain_Freeze | DCA.Op_Domain_Unfreeze | DCA.Op_Domain_Revoke then
         return;
      end if;
      declare
         Ep : constant CuBit.Handles.Endpoint :=
           CuBit.Handles.Services.Process_Manager.Handle (Startup.Domain_Control.Value);
      begin
         if not CuBit.Handles.Valid (Ep) then
            return;
         end if;
         Msg := DCI.To_Message (DCA.Encode_Domain_Target (Op, Target));
         Tag := capCall (Ep, Msg, Deadline_After (2_000));
         OK := Tag /= NULL_TAG and then Tag.label = DCA.Reply_Broker_OK;
      end;
   end Control_Zone;

   procedure Spawn_Zone
     (Parent_Word : Unsigned_64;
      Label       : String;
      Color_RGB   : Unsigned_32;
      Net_Mode    : Natural;
      Shielded    : Boolean;
      Headless    : Boolean;
      Ephemeral   : Boolean;
      Allow_Write : Boolean;
      Require_HW  : Boolean;
      Port_First  : Unsigned_16;
      Port_Last   : Unsigned_16;
      Sub_Path    : String;
      New_Domain  : out Unsigned_64;
      OK          : out Boolean)
   is
      Parent_Id : constant DI.Domain_Identity :=
        (if Parent_Word = 0 then DI.System_Domain else DI.From_Word (Parent_Word));
      Net_Pol   : DCA.Net_Access_Policy;
      Sp        : DCA.Spawn_Sub_Spec;
      Enc       : DCA.Encoded_Control;
      Msg       : Message;
      Tag       : MessageTag;
   begin
      New_Domain := 0;
      OK := False;
      Ensure_Loan;
      if not Loan_Init or else not Startup.Domain_Control.Present or else Label'Length = 0 then
         return;
      end if;

      case Net_Mode is
         when 0      => Net_Pol := DCA.Net_Offline;
         when 1      => Net_Pol := DCA.Net_Web;
         when others => Net_Pol := DCA.Net_Full;
      end case;
      if Port_First > 0 and then Net_Pol.Allow_Network then
         Net_Pol.Allow_Listen := True;
      end if;

      Next_Seg := Next_Seg + 1;
      Sp :=
        (Parent_Domain        => Parent_Id,
         Principal            => DCA.Principal_Standard_User,
         Network              => Net_Pol,
         Storage              =>
           (Has_Root          => True,
            Allow_Write       => Allow_Write,
            Allow_System_RO   => Net_Mode /= 0 or else not Shielded,
            Ephemeral         => Ephemeral,
            Agent_Work_Scope  => False,
            Agent_Personal_RO => False,
            Segment_Id        => Next_Seg),
         Shielded             => Shielded,
         Headless             => Headless,
         Require_Hardware_Key => Require_HW,
         Rank                 => 1,
         Subdomain_Budget     => 1);

      Enc := DCA.Encode_Spawn_Sub (Sp);
      Msg := DCI.To_Message (Enc);

      declare
         Ep   : constant CuBit.Handles.Endpoint :=
           CuBit.Handles.Services.Process_Manager.Handle (Startup.Domain_Control.Value);
         Meta : DCA.Domain_Create_Meta with Import, Address => Loan.Base;
         N    : constant Natural := Natural'Min (Label'Length, DCA.Max_Label_Bytes);
         SN   : constant Natural := Natural'Min (Sub_Path'Length, DCA.Max_Sub_Path_Bytes);
      begin
         if not CuBit.Handles.Valid (Ep) then
            return;
         end if;
         Meta := (others => <>);
         Meta.Accent_RGB := (if Color_RGB /= 0 then Color_RGB else 16#10B981#);
         Meta.Label_Len := Unsigned_8 (N);
         for J in 1 .. N loop
            Meta.Label (J) := Label (Label'First + J - 1);
         end loop;
         Meta.Sub_Path_Len := Unsigned_8 (SN);
         for J in 1 .. SN loop
            Meta.Sub_Path (J) := Sub_Path (Sub_Path'First + J - 1);
         end loop;
         Meta.Listen_Port_First := Port_First;
         Meta.Listen_Port_Last  := (if Port_Last >= Port_First then Port_Last else Port_First);

         Tag := ML.Call_Lending
           (Ep, Msg, Loan, Writable => False, Deadline => Deadline_After (2_000));
         if Tag /= NULL_TAG and then Tag.label = DCA.Reply_Broker_OK then
            New_Domain := Msg.words (0);
            OK := True;
         end if;
      end;
   end Spawn_Zone;

end Bridge_Topology;
