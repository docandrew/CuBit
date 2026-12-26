------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Native IPC & event shell for Zones (zones.app), delegating all UI layout
--  and CuBit Isometric rendering to Zones_View.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with System.Storage_Elements; use System.Storage_Elements;
with CCL.Setting_Codecs.Trust_Policy;
with CCL.Setting_Codecs.Trust_Zone;
with Clipboard_Chords;
with CuBit.Canonical_Readers;
with CuBit.Console_Route;
with CuBit.Domain_Control_IPC;
with CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Services;
with CuBit.Keys;
with CuBit.Log_Protocol;
with CuBit.Log_Records;
with CuBit.Logging;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Process_Calls;
with CuBit.Process_Observer;
with CuBit.Settings;
with CuBit.UI;
with CuBit.UI.App;
with CuBit.UI.Clipboard;
with CuBit.UI.Color_Wheel;
with CuBit.UI.Controls;
with CuBit.UI.Input;
with CuBit.UI.Menus;
with CuBit.UI.Message_Dialogs;
with CuBit.UI.Node_Graphs;
with CuBit.UI.State;
with CuBit.UI.Tooltips;
with Domain_Control_ABI;
with Domain_Identities;
with Startup;
with Zones_Model;
with Zones_View;

procedure Main is
   package DCA   renames Domain_Control_ABI;
   package DCI   renames CuBit.Domain_Control_IPC;
   package DI    renames Domain_Identities;
   package H     renames CuBit.Handles;
   package HIPC  renames CuBit.Handles.IPC;
   package PO    renames CuBit.Process_Observer;
   package LP    renames CuBit.Log_Protocol;
   package Keys  renames CuBit.Keys;
   package CR    renames CuBit.Canonical_Readers;
   package TZ    renames CCL.Setting_Codecs.Trust_Zone;
   package TP    renames CCL.Setting_Codecs.Trust_Policy;
   package CW    renames CuBit.UI.Color_Wheel;
   package Menus renames CuBit.UI.Menus;
   package MD    renames CuBit.UI.Message_Dialogs;
   package NG    renames CuBit.UI.Node_Graphs;
   package Tips  renames CuBit.UI.Tooltips;
   package M     renames Zones_Model;
   package ZV    renames Zones_View;

   use type Clipboard_Chords.Command, CuBit.UI.Clipboard.Outcome,
            CuBit.Settings.Outcome, CW.Picker_Part,
            Keys.Key, DCA.Wire_Principal_Kind, LP.Status,
            TP.Policy_Auth_Value, TZ.Zone_Network_Value, TZ.Zone_Auth_Value,
            TZ.Zone_Principal_Value, ZV.View_Mode, ZV.Modal_Mode;

   INITIAL_WIDTH    : constant Positive := 1_080;
   INITIAL_HEIGHT   : constant Positive := 690;
   MIN_WIDTH        : constant Positive := 820;
   MIN_HEIGHT       : constant Positive := 540;
   POLL_INTERVAL_MS : constant Unsigned_64 := 1_500;

   type Canvas_Drag_Mode is (Drag_None, Drag_Pan, Drag_Node);

   Win      : CuBit.UI.App.Window;
   UI       : CuBit.UI.State.UI_State;
   Controls : CuBit.UI.Controls.Control_Map;
   V        : aliased ZV.View_State;

   --  Capabilities obtained from Startup.
   Has_Observer     : Boolean := False;
   Control_Endpoint : H.Endpoint := H.No_Endpoint;
   Query_Endpoint   : H.Endpoint := H.No_Endpoint;

   --  Shared reusable IPC loan buffer (1 page = 4 KiB).
   Loan_Buf   : CuBit.Memory_Loans.Buffer;
   Loan_Ready : Boolean := False;

   --  Saved user-dragged node positions keyed by Domain_Word.
   Last_Zone_Count : M.Zone_Count := 0;
   Saved_Words     : array (M.Zone_Index) of Unsigned_64 := [others => 0];
   Saved_Pos       : M.Node_Position_Array := [others => <>];
   Saved_Count     : M.Zone_Count := 0;

   Drag_Mode         : Canvas_Drag_Mode := Drag_None;
   Drag_Node_Idx     : Natural := 0;
   Drag_Start_SX     : Integer := 0;
   Drag_Start_SY     : Integer := 0;
   Drag_Orig_X       : Integer := 0;
   Drag_Orig_Y       : Integer := 0;
   Drag_Moved        : Boolean := False;
   Last_Pointer_X    : Natural := 0;
   Last_Pointer_Y    : Natural := 0;
   Swallow_Next_Text : Boolean := False;
   Color_Drag_Part   : CW.Picker_Part := CW.Part_None;
   Next_Seg_Id       : Unsigned_32 := 200;

   type Declared_Auth_Entry is record
      Label     : String (1 .. 24) := [others => ' '];
      Label_Len : Natural range 0 .. 24 := 0;
      Min_Auth  : Unsigned_8 := 0;
   end record;
   Declared_Auths      : array (1 .. 16) of Declared_Auth_Entry;
   Declared_Auth_Count : Natural range 0 .. 16 := 0;

   Log_Reader     : CuBit.Logging.Reader := CuBit.Logging.Bound_To (Startup.Log_Observer);
   Log_Subscribed : Boolean := False;
   Next_Poll_Ms   : Unsigned_64 := 0;

   procedure Copy_Text (Dst : out String; Dst_Len : out Natural; Src : String) is
      N : constant Natural := Natural'Min (Src'Length, Dst'Length);
   begin
      Dst := [others => ' '];
      if N > 0 then
         Dst (Dst'First .. Dst'First + N - 1) := Src (Src'First .. Src'First + N - 1);
      end if;
      Dst_Len := N;
   end Copy_Text;

   procedure Set_Policy_Badge (Text : String) is
   begin
      Copy_Text (V.Policy_Text, V.Policy_Len, Text);
   end Set_Policy_Badge;

   function Deadline_After (Delta_Ms : Unsigned_64) return Unsigned_64 is
     (CuBit.Monotonic.Milliseconds + Delta_Ms);

   procedure Sync_Selected_Index is
   begin
      V.Selected_Idx := 0;
      if V.Zone_Count = 0 then
         V.Selected_Word := 0;
         return;
      end if;
      if V.Selected_Word /= 0 then
         for I in 1 .. V.Zone_Count loop
            if V.Zones (I).Domain_Word = V.Selected_Word then
               V.Selected_Idx := I;
               return;
            end if;
         end loop;
      end if;
      V.Selected_Idx :=
        (if V.Order_Count >= 2 then V.Order (2)
         elsif V.Order_Count >= 1 then V.Order (1)
         else 1);
      V.Selected_Word := V.Zones (V.Selected_Idx).Domain_Word;
   end Sync_Selected_Index;

   procedure Step_Selection (Delta_Step : Integer) is
      Cur_Pos : Natural := 1;
      New_Pos : Integer;
   begin
      if V.Order_Count = 0 then
         return;
      end if;
      for K in 1 .. V.Order_Count loop
         if V.Order (K) = V.Selected_Idx then
            Cur_Pos := K;
            exit;
         end if;
      end loop;
      New_Pos := Integer'Max (1, Integer'Min (Integer (V.Order_Count), Integer (Cur_Pos) + Delta_Step));
      V.Selected_Idx := V.Order (M.Zone_Index (New_Pos));
      V.Selected_Word := V.Zones (V.Selected_Idx).Domain_Word;
   end Step_Selection;

   procedure Load_Trust_Config is
      function To_Wire_Principal (P : TZ.Zone_Principal_Value) return DCA.Wire_Principal_Kind is
        (case P is
            when TZ.Machine_Owner    => DCA.Principal_Machine_Owner,
            when TZ.Admin_User       => DCA.Principal_Admin_User,
            when TZ.Standard_User    => DCA.Principal_Standard_User,
            when TZ.Autonomous_Agent => DCA.Principal_Autonomous_Agent,
            when TZ.Ephemeral_Guest  => DCA.Principal_Ephemeral_Guest);

      function Auth_Code_Of (A : TZ.Zone_Auth_Value) return Unsigned_8 is
        (case A is
            when TZ.None          => 0,
            when TZ.Password      => 1,
            when TZ.Hardware_Key  => 2,
            when TZ.Federated_MFA => 3);

      procedure Visit_Zone (Member : String) is
         R : constant Startup.Settings.Trust_Zone.Reading := Startup.Settings.Trust_Zone.Read (Member);
      begin
         if R.Kind /= CuBit.Settings.Present then
            return;
         end if;
         declare
            Cfg : TZ.Trust_Zone_Value renames R.Item;
            Lbl : constant String := CR.Image (Cfg.label);
         begin
            if Lbl'Length = 0 then
               return;
            end if;
            if Cfg.template then
               if V.Template_Count = M.Max_Templates then
                  return;
               end if;
               V.Template_Count := V.Template_Count + 1;
               declare
                  T : M.Template_Record renames V.Templates (V.Template_Count);
               begin
                  T :=
                    (Principal        => To_Wire_Principal (Cfg.principal),
                     Accent_RGB       => Shift_Left (Unsigned_32 (Cfg.color.red), 16)
                       or Shift_Left (Unsigned_32 (Cfg.color.green), 8)
                       or Unsigned_32 (Cfg.color.blue),
                     Shielded         => Cfg.shielded,
                     Allow_Network    => Cfg.network.profile /= TZ.None,
                     Allow_LAN        => Cfg.network.profile = TZ.Standard and then Cfg.network.lan,
                     Ephemeral        => Cfg.storage.ephemeral,
                     Require_HWKey    => Cfg.unlock.auth = TZ.Hardware_Key,
                     Rank             => DCA.Wire_Rank (Cfg.rank),
                     Subdomain_Budget => DCA.Wire_Subdomain_Depth (Cfg.subdomains),
                     others           => <>);
                  Copy_Text (T.Label, T.Label_Len, Lbl);
               end;
            elsif Declared_Auth_Count < Declared_Auths'Last then
               Declared_Auth_Count := Declared_Auth_Count + 1;
               Copy_Text
                 (Declared_Auths (Declared_Auth_Count).Label,
                  Declared_Auths (Declared_Auth_Count).Label_Len, Lbl);
               Declared_Auths (Declared_Auth_Count).Min_Auth := Auth_Code_Of (Cfg.unlock.auth);
            end if;
         end;
      end Visit_Zone;

      procedure Scan_Zones is new Startup.Settings.Trust_Zone.For_Each (Visit_Zone);
      Pol_R        : constant Startup.Settings.Trust_Policy.Reading := Startup.Settings.Trust_Policy.Read;
      Scan_Outcome : CuBit.Settings.Outcome;
   begin
      V.Template_Count := 0;
      Declared_Auth_Count := 0;
      Set_Policy_Badge ("Policy: Default");

      if Pol_R.Kind = CuBit.Settings.Present then
         case Pol_R.Item.admin_min_auth is
            when TP.Password      => Set_Policy_Badge ("Admin: Password");
            when TP.Hardware_Key  => Set_Policy_Badge ("Admin: HW Key");
            when TP.Federated_MFA => Set_Policy_Badge ("Admin: SSO MFA");
         end case;
      end if;

      Scan_Zones (Scan_Outcome);
      pragma Unreferenced (Scan_Outcome);
   end Load_Trust_Config;

   procedure Query_Zone_Authority (Idx : M.Zone_Index) is
      Enc : constant DCA.Encoded_Control :=
        DCA.Encode_Authority_Query
          ((Target_PID    => 0,
            Target_Domain => DI.From_Word (V.Zones (Idx).Domain_Word)));
      Msg : Message := DCI.To_Message (Enc);
      Tag : MessageTag;
   begin
      if not H.Valid (Query_Endpoint) or else not Loan_Ready then
         return;
      end if;
      Tag := CuBit.Memory_Loans.Call_Lending
        (Query_Endpoint, Msg, Loan_Buf, Writable => True,
         Deadline => Deadline_After (1_000));
      CuBit.Memory_Loans.Revoke_Peers (Loan_Buf);
      if Tag /= NULL_TAG and then Tag.label = DCA.Reply_Broker_OK then
         declare
            Snap : DCA.Authority_Snapshot with Import, Address => Loan_Buf.Base;
            Z    : M.Zone_Record renames V.Zones (Idx);
            SRL  : constant Natural := Natural'Min (Natural (Snap.Storage_Root_Len), Z.Storage_Root'Length);
            FSL  : constant Natural := Natural'Min (Natural (Snap.FS_Summary_Len), Z.FS_Summary'Length);
            BL   : constant Natural := Natural'Min (Natural (Snap.Basis_Len), Z.Basis'Length);
         begin
            Z.Auth_Flags := Snap.Flags;
            Z.Principal_Kind := Snap.Principal_Kind;
            Z.Auth_Level := Snap.Auth_Level;
            Z.Subdomain_Budget := Snap.Subdomain_Budget;
            Z.Allowed_Roles_Mask := Snap.Allowed_Roles_Mask;
            Z.Max_Connections := Snap.Max_Connections;
            Copy_Text (Z.Storage_Root, Z.Storage_Root_Len, String (Snap.Storage_Root (1 .. SRL)));
            Copy_Text (Z.FS_Summary, Z.FS_Summary_Len, String (Snap.FS_Summary (1 .. FSL)));
            Copy_Text (Z.Basis, Z.Basis_Len, String (Snap.Basis (1 .. BL)));
            Z.Authority_Loaded := True;
         end;
      end if;
   end Query_Zone_Authority;

   procedure Query_Processes_By_Zone is
      First : Unsigned_64 := 0;
      Total : Unsigned_64 := 1;

      function Read_LE (Page : Storage_Array; Off, N : Natural) return Unsigned_64 is
         Acc : Unsigned_64 := 0;
      begin
         for B in 0 .. N - 1 loop
            Acc := Acc or Shift_Left (Unsigned_64 (Page (Storage_Offset (Off + B + 1))), B * 8);
         end loop;
         return Acc;
      end Read_LE;
   begin
      for I in 1 .. V.Zone_Count loop
         V.Zones (I).Memory_KiB := 0;
         V.Zones (I).Proc_Count := 0;
      end loop;
      if not Has_Observer or else not Loan_Ready then
         return;
      end if;

      for Page_Num in 1 .. 8 loop
         exit when First >= Total;
         declare
            Req   : Message := NULL_MESSAGE;
            Reply : MessageTag;
            Page  : Storage_Array (1 .. PO.Page_Bytes) with Import, Address => Loan_Buf.Base;
         begin
            Req.tag := (label => PO.List_Label, length => PO.Paged_Request_Words,
                        protocol => 0, ipc => <>, reserved => 0);
            Req.words := [0 => 0, 1 => First, 2 => 0, 3 => 0];
            Reply := CuBit.Memory_Loans.Call_Lending
              (Startup.Process_Observer, Req, Loan_Buf, Writable => True, Deadline => Deadline_After (1_500));
            CuBit.Memory_Loans.Revoke_Peers (Loan_Buf);
            exit when Reply = NULL_TAG or else Req.words (0) /= 16#F000#;
            declare
               Written : constant Natural := Natural'Min (Natural (Req.words (1)), PO.Page_Records);
            begin
               Total := Req.words (2);
               exit when Written = 0;
               for K in 0 .. Written - 1 loop
                  declare
                     Base    : constant Natural := K * PO.Record_Bytes;
                     Pid     : constant Unsigned_64 := Read_LE (Page, Base + PO.Pid_Offset, 8);
                     Frames  : constant Unsigned_64 := Read_LE (Page, Base + PO.Frames_Offset, 4);
                     Dom_W   : constant Unsigned_64 := Read_LE (Page, Base + PO.Domain_Offset, 8);
                     NLen    : constant Natural :=
                       Natural'Min (Natural (Page (Storage_Offset (Base + PO.Name_Length_Offset + 1))), PO.Name_Bytes);
                     Eff_Dom : constant Unsigned_64 :=
                       (if Dom_W = 0 then DI.To_Word (DI.System_Domain) else Dom_W);
                  begin
                     for Z_Idx in 1 .. V.Zone_Count loop
                        if V.Zones (Z_Idx).Domain_Word = Eff_Dom then
                           V.Zones (Z_Idx).Memory_KiB := V.Zones (Z_Idx).Memory_KiB + Frames * 4;
                           declare
                              Tmp_Name : String (1 .. 20) := [others => ' '];
                           begin
                              for C_I in 1 .. NLen loop
                                 Tmp_Name (C_I) := Character'Val (Page (Storage_Offset (Base + PO.Name_Offset + C_I)));
                              end loop;
                              if NLen > 0 and then Tmp_Name (1 .. NLen) /= "Idle"
                                and then V.Zones (Z_Idx).Proc_Count < M.Max_Room_Procs
                              then
                                 V.Zones (Z_Idx).Proc_Count := V.Zones (Z_Idx).Proc_Count + 1;
                                 V.Zones (Z_Idx).Procs (V.Zones (Z_Idx).Proc_Count) :=
                                   (PID => Pid, Mem_KiB => Frames * 4, Name => Tmp_Name, Name_Len => NLen);
                              end if;
                           end;
                           exit;
                        end if;
                     end loop;
                  end;
               end loop;
               First := First + Unsigned_64 (Written);
            end;
         end;
      end loop;
   end Query_Processes_By_Zone;

   procedure Refresh_Zones is
      Msg : Message := NULL_MESSAGE;
      Tag : MessageTag;
   begin
      if not H.Valid (Query_Endpoint) or else not Loan_Ready then
         V.Zone_Count := 0;
         V.Order_Count := 0;
         return;
      end if;

      Msg.tag := (label => DCA.Op_Domain_List, length => 0,
                  protocol => 0, ipc => <>, reserved => 0);
      Tag := CuBit.Memory_Loans.Call_Lending
        (Query_Endpoint, Msg, Loan_Buf, Writable => True,
         Deadline => Deadline_After (1_500));
      CuBit.Memory_Loans.Revoke_Peers (Loan_Buf);
      if Tag = NULL_TAG or else Tag.label /= DCA.Reply_Broker_OK then
         ZV.Set_Notice (V, "procmgr Trust Map query failed.");
         return;
      end if;

      declare
         Raw_Count : constant Natural := Natural'Min (Natural (Msg.words (0)), M.Max_Zones);
         Entries   : array (1 .. M.Max_Zones) of DCA.Trust_Map_Entry
           with Import, Address => Loan_Buf.Base;
      begin
         V.Zone_Count := Raw_Count;
         for I in 1 .. V.Zone_Count loop
            declare
               E    : DCA.Trust_Map_Entry renames Entries (I);
               Z    : M.Zone_Record renames V.Zones (I);
               LLen : constant Natural := Natural'Min (Natural (E.Label_Len), Z.Label'Length);
            begin
               Z := (others => <>);
               Z.Domain_Word := E.Domain_Word;
               Z.Parent_Word := E.Parent_Word;
               Z.Flags := E.Flags;
               Z.Accent_RGB := (if E.Accent_RGB /= 0 then E.Accent_RGB else 16#2E7180#);
               Z.Rank := E.Rank;
               Z.Depth := E.Depth;
               Z.Process_Count := Natural (E.Process_Count);
               for J in 1 .. LLen loop
                  Z.Label (J) := E.Label (J);
               end loop;
               Z.Label_Len := LLen;
            end;
         end loop;
      end;

      M.Build_Hierarchy_Order (V.Zones, V.Zone_Count, V.Order, V.Depths, V.Order_Count);
      Sync_Selected_Index;
      Query_Processes_By_Zone;

      for I in 1 .. V.Zone_Count loop
         Query_Zone_Authority (I);
         declare
            Lbl : constant String := ZV.Zone_Label_Of (V, I);
         begin
            for D in 1 .. Declared_Auth_Count loop
               if Declared_Auths (D).Label_Len = Lbl'Length
                 and then Declared_Auths (D).Label (1 .. Declared_Auths (D).Label_Len) = Lbl
               then
                  if Declared_Auths (D).Min_Auth > V.Zones (I).Auth_Level then
                     V.Zones (I).Auth_Level := Declared_Auths (D).Min_Auth;
                  end if;
                  exit;
               end if;
            end loop;
         end;
      end loop;

      M.Compute_Venn_Layout (V.Zones, V.Order, V.Order_Count, V.Node_Pos);
      for I in 1 .. V.Zone_Count loop
         for S in 1 .. Saved_Count loop
            if Saved_Words (S) = V.Zones (I).Domain_Word and then Saved_Pos (S).Placed then
               V.Node_Pos (I) := Saved_Pos (S);
               exit;
            end if;
         end loop;
      end loop;
      M.Compute_Venn_Boundaries (V.Zones, V.Node_Pos, V.Zone_Count, V.Venn_Bounds);
      if V.Zone_Count /= Last_Zone_Count then
         Last_Zone_Count := V.Zone_Count;
         V.Auto_Fit_Pending := True;
      end if;
   end Refresh_Zones;

   procedure Save_Dragged_Positions is
   begin
      Saved_Count := V.Zone_Count;
      for I in 1 .. V.Zone_Count loop
         Saved_Words (I) := V.Zones (I).Domain_Word;
         Saved_Pos (I)   := V.Node_Pos (I);
      end loop;
   end Save_Dragged_Positions;

   procedure Reset_Tidy_Layout is
   begin
      Saved_Count := 0;
      M.Compute_Venn_Layout (V.Zones, V.Order, V.Order_Count, V.Node_Pos);
      M.Compute_Venn_Boundaries (V.Zones, V.Node_Pos, V.Zone_Count, V.Venn_Bounds);
      V.Auto_Fit_Pending := True;
   end Reset_Tidy_Layout;

   function Contains_CI (Haystack, Needle : String) return Boolean is
      function Low (C : Character) return Character is
        (if C in 'A' .. 'Z' then Character'Val (Character'Pos (C) + 32) else C);
   begin
      if Needle'Length = 0 or else Needle'Length > Haystack'Length then
         return False;
      end if;
      for Start in Haystack'First .. Haystack'Last - Needle'Length + 1 loop
         declare
            Match : Boolean := True;
         begin
            for J in 0 .. Needle'Length - 1 loop
               if Low (Haystack (Start + J)) /= Low (Needle (Needle'First + J)) then
                  Match := False;
                  exit;
               end if;
            end loop;
            if Match then
               return True;
            end if;
         end;
      end loop;
      return False;
   end Contains_CI;

   procedure Push_Audit_Line (Time_Ms : Unsigned_64; Sev : Unsigned_8; Msg : String) is
      Is_T : constant Boolean :=
        Contains_CI (Msg, "domain") or else Contains_CI (Msg, "trust")
        or else Contains_CI (Msg, "zone") or else Contains_CI (Msg, "membrane")
        or else Contains_CI (Msg, "withheld") or else Contains_CI (Msg, "refused")
        or else Contains_CI (Msg, "procmgr");
      N    : constant Natural := Natural'Min (Msg'Length, 120);
   begin
      if N = 0 then
         return;
      end if;
      if V.Audit_Count = M.Max_Audit_Rows then
         for I in 1 .. M.Max_Audit_Rows - 1 loop
            V.Audit_Rows (I) := V.Audit_Rows (I + 1);
         end loop;
      else
         V.Audit_Count := V.Audit_Count + 1;
      end if;
      V.Audit_Rows (V.Audit_Count) :=
        (Time_Ms  => Time_Ms,
         Severity => Sev,
         Is_Trust => Is_T,
         Text     => [others => ' '],
         Text_Len => N);
      V.Audit_Rows (V.Audit_Count).Text (1 .. N) := Msg (Msg'First .. Msg'First + N - 1);
   end Push_Audit_Line;

   procedure Poll_Audit_Log is
      Event   : LP.Event;
      Missing : LP.Omission;
      Tally   : LP.Source_Tally;
      Status  : LP.Status := LP.Unavailable;
      Txt_Buf : CuBit.Log_Records.Text_Buffer;
      Txt_Len : CuBit.Log_Records.Text_Count;
   begin
      if not V.Has_Log_Observer then
         return;
      end if;
      if not Log_Subscribed then
         CuBit.Logging.Subscribe (Log_Reader, Status, Limit_Ms => 1_000);
         if Status in LP.OK | LP.Empty | LP.Gap then
            Log_Subscribed := True;
         else
            return;
         end if;
      end if;
      for Step in 1 .. 24 loop
         CuBit.Logging.Read_Next (Log_Reader, Event, Missing, Tally, Status);
         exit when Status not in LP.OK | LP.Gap | LP.Summary;
         if Status = LP.OK then
            CuBit.Log_Records.Text_Into (Event.Data, Txt_Buf, Txt_Len);
            if Txt_Len > 0 then
               Push_Audit_Line
                 (Event.Monotonic_Ms,
                  Unsigned_8 (CuBit.Log_Records.Severity'Pos (CuBit.Log_Records.Level (Event.Data))),
                  Txt_Buf (1 .. Txt_Len));
            end if;
         end if;
      end loop;
   end Poll_Audit_Log;

   procedure Apply_Template_To_Modal (T_Idx : Natural) is
      Accepted : Boolean;
      pragma Warnings (Off, Accepted);
   begin
      V.Modal_Tmpl_Idx := T_Idx;
      if T_Idx = 0 or else T_Idx > V.Template_Count then
         V.Modal_Principal := DCA.Principal_Standard_User;
         CW.RGB_To_HSV (CW.Default_Presets (3), V.Modal_Hue, V.Modal_Sat, V.Modal_Val);
         V.Modal_Net_Mode := 2;
         V.Modal_Shielded := False;
         V.Modal_Ephemeral := False;
         V.Modal_HWKey := False;
         V.Modal_Rank := 0;
         V.Modal_Budget := 2;
         return;
      end if;
      declare
         T : M.Template_Record renames V.Templates (T_Idx);
      begin
         V.Modal_Principal := T.Principal;
         V.Modal_Shielded := T.Shielded;
         V.Modal_Ephemeral := T.Ephemeral;
         V.Modal_HWKey := T.Require_HWKey;
         V.Modal_Rank := T.Rank;
         V.Modal_Budget := T.Subdomain_Budget;
         if not T.Allow_Network then
            V.Modal_Net_Mode := 0;
         elsif not T.Allow_LAN then
            V.Modal_Net_Mode := 1;
         else
            V.Modal_Net_Mode := 2;
         end if;
         CW.RGB_To_HSV (CuBit.UI.Color (T.Accent_RGB), V.Modal_Hue, V.Modal_Sat, V.Modal_Val);
         if ZV.Name_Edits.Length (V.Modal_Name) = 0 then
            ZV.Name_Edits.Initialize (V.Modal_Name, T.Label (1 .. T.Label_Len), Accepted);
         end if;
      end;
   end Apply_Template_To_Modal;

   procedure Open_New_Zone_Modal is
      Accepted : Boolean;
      pragma Warnings (Off, Accepted);
   begin
      if not V.Has_Control then
         ZV.Set_Notice (V, "Read-only mode: run Zones with domain-control authority.");
         return;
      end if;
      ZV.Name_Edits.Initialize (V.Modal_Name, "", Accepted);
      ZV.Subpath_Edits.Initialize (V.Modal_Subpath, "", Accepted);
      ZV.Port_Edits.Initialize (V.Modal_Port, "", Accepted);
      V.Modal_Focus := ZV.Focus_Name;
      V.Modal_Subdomain := False;
      V.Modal_Headless := False;
      V.Modal_Read_Only := False;
      if V.Template_Count > 0 then
         Apply_Template_To_Modal (1);
      else
         Apply_Template_To_Modal (0);
      end if;
      V.Active_Modal := ZV.New_Zone_Modal;
   end Open_New_Zone_Modal;

   procedure Parse_Port_Range
     (Text  : String;
      First : out Unsigned_16;
      Last  : out Unsigned_16;
      Valid : out Boolean)
   is
      Dash : Natural := 0;
      function Parse_One (S : String; Val : out Unsigned_16) return Boolean is
         Acc : Unsigned_32 := 0;
      begin
         Val := 0;
         if S'Length = 0 or else S'Length > 5 then
            return False;
         end if;
         for C of S loop
            if C not in '0' .. '9' then
               return False;
            end if;
            Acc := Acc * 10 + Unsigned_32 (Character'Pos (C) - Character'Pos ('0'));
            if Acc > 65_535 then
               return False;
            end if;
         end loop;
         if Acc = 0 then
            return False;
         end if;
         Val := Unsigned_16 (Acc);
         return True;
      end Parse_One;
   begin
      First := 0;
      Last  := 0;
      Valid := True;
      if Text'Length = 0 then
         return;
      end if;
      for I in Text'Range loop
         if Text (I) = '-' then
            if Dash /= 0 then
               Valid := False;
               return;
            end if;
            Dash := I;
         end if;
      end loop;
      if Dash = 0 then
         if Parse_One (Text, First) then
            Last := First;
         else
            Valid := False;
         end if;
      elsif Dash = Text'First or else Dash = Text'Last then
         Valid := False;
      else
         if not Parse_One (Text (Text'First .. Dash - 1), First)
           or else not Parse_One (Text (Dash + 1 .. Text'Last), Last)
           or else First > Last
         then
            First := 0;
            Last := 0;
            Valid := False;
         end if;
      end if;
   end Parse_Port_Range;

   procedure Execute_Create_Zone is
      Name_Str   : constant String := ZV.Name_Edits.Content (V.Modal_Name);
      Sub_Str    : constant String := ZV.Subpath_Edits.Content (V.Modal_Subpath);
      Port_Str   : constant String := ZV.Port_Edits.Content (V.Modal_Port);
      Port_First : Unsigned_16 := 0;
      Port_Last  : Unsigned_16 := 0;
      Port_OK    : Boolean := True;
      Parent_D   : DI.Domain_Identity := DI.No_Domain;
      Net_Pol    : DCA.Net_Access_Policy := DCA.Net_Full;
      Sp         : DCA.Spawn_Sub_Spec;
      Enc        : DCA.Encoded_Control;
      Msg        : Message;
      Tag        : MessageTag;
   begin
      if not V.Has_Control or else not Loan_Ready then
         ZV.Set_Notice (V, "domain-control endpoint unavailable.");
         V.Active_Modal := ZV.No_Modal;
         return;
      end if;
      if Name_Str'Length = 0 then
         ZV.Set_Notice (V, "Enter a Zone name before creating.");
         return;
      end if;
      if V.Modal_Net_Mode /= 0 and then Port_Str'Length > 0 then
         Parse_Port_Range (Port_Str, Port_First, Port_Last, Port_OK);
         if not Port_OK then
            ZV.Set_Notice (V, "Invalid listen port: use a number (8080) or range (8000-8090).");
            return;
         end if;
      end if;
      if V.Modal_Subdomain and then ZV.Selected_Zone_Valid (V)
        and then not M.Is_System_Zone (V.Zones (V.Selected_Idx))
      then
         Parent_D := DI.From_Word (V.Zones (V.Selected_Idx).Domain_Word);
      end if;

      case V.Modal_Net_Mode is
         when 0      => Net_Pol := DCA.Net_Offline;
         when 1      => Net_Pol := DCA.Net_Web;
         when others => Net_Pol := DCA.Net_Full;
      end case;
      if Port_First > 0 and then Net_Pol.Allow_Network then
         Net_Pol.Allow_Listen := True;
      end if;

      Next_Seg_Id := Next_Seg_Id + 1;
      Sp :=
        (Parent_Domain        => Parent_D,
         Principal            => V.Modal_Principal,
         Network              => Net_Pol,
         Storage              =>
           (Has_Root          => True,
            Allow_Write       => not V.Modal_Read_Only,
            Allow_System_RO   => V.Modal_Net_Mode /= 0 or else not V.Modal_Shielded,
            Ephemeral         => V.Modal_Ephemeral,
            Agent_Work_Scope  => False,
            Agent_Personal_RO => False,
            Segment_Id        => Next_Seg_Id),
         Shielded             => V.Modal_Shielded,
         Headless             => V.Modal_Headless,
         Require_Hardware_Key => V.Modal_HWKey,
         Rank                 => V.Modal_Rank,
         Subdomain_Budget     => V.Modal_Budget);

      Enc := DCA.Encode_Spawn_Sub (Sp);
      Msg := DCI.To_Message (Enc);

      declare
         Meta : DCA.Domain_Create_Meta with Import, Address => Loan_Buf.Base;
         N    : constant Natural := Natural'Min (Name_Str'Length, DCA.Max_Label_Bytes);
         SN   : constant Natural :=
           (if V.Modal_Subdomain then Natural'Min (Sub_Str'Length, DCA.Max_Sub_Path_Bytes) else 0);
      begin
         Meta := (others => <>);
         Meta.Accent_RGB := Unsigned_32 (CW.HSV_To_RGB (V.Modal_Hue, V.Modal_Sat, V.Modal_Val));
         Meta.Label_Len := Unsigned_8 (N);
         for J in 1 .. N loop
            Meta.Label (J) := Name_Str (Name_Str'First + J - 1);
         end loop;
         Meta.Sub_Path_Len := Unsigned_8 (SN);
         for J in 1 .. SN loop
            Meta.Sub_Path (J) := Sub_Str (Sub_Str'First + J - 1);
         end loop;
         Meta.Listen_Port_First := Port_First;
         Meta.Listen_Port_Last  := Port_Last;
      end;

      Tag := CuBit.Memory_Loans.Call_Lending
        (Control_Endpoint, Msg, Loan_Buf, Writable => False,
         Deadline => Deadline_After (2_000));
      CuBit.Memory_Loans.Revoke_Peers (Loan_Buf);
      V.Active_Modal := ZV.No_Modal;
      if Tag /= NULL_TAG and then Tag.label = DCA.Reply_Broker_OK then
         V.Selected_Word := Msg.words (0);
         Refresh_Zones;
         V.Auto_Fit_Pending := True;
         ZV.Set_Notice (V, "Created Trust Zone """ & Name_Str & """.");
         Push_Audit_Line (CuBit.Monotonic.Milliseconds, 2, "zones.app: created Trust Zone " & Name_Str);
      else
         ZV.Set_Notice
           (V,
            (if Tag = NULL_TAG then "procmgr failed to create zone."
             elsif Tag.label = DCA.Reply_Broker_Denied then "procmgr refused zone creation (policy / subdomain attenuation)."
             elsif Tag.label = DCA.Reply_Broker_Full then "Trust Domain registry is full."
             else "procmgr failed to create zone."));
      end if;
   end Execute_Create_Zone;

   procedure Execute_Toggle_Freeze is
   begin
      if not V.Has_Control or else not ZV.Selected_Zone_Valid (V) then
         ZV.Set_Notice (V, "Read-only mode: Pause/Resume requires domain-control.");
         return;
      elsif M.Is_System_Zone (V.Zones (V.Selected_Idx)) then
         ZV.Set_Notice (V, "System Core zone cannot be paused.");
         return;
      end if;
      declare
         Was_Frozen : constant Boolean := M.Is_Frozen (V.Zones (V.Selected_Idx));
         Lbl        : constant String := ZV.Zone_Label_Of (V, V.Selected_Idx);
         Msg        : Message := DCI.To_Message
           (DCA.Encode_Domain_Target
              ((if Was_Frozen then DCA.Op_Domain_Unfreeze else DCA.Op_Domain_Freeze),
               DI.From_Word (V.Zones (V.Selected_Idx).Domain_Word)));
         Tag        : constant MessageTag := HIPC.Call (Control_Endpoint, Msg, Deadline_After (2_000));
      begin
         if Tag /= NULL_TAG and then Tag.label = DCA.Reply_Broker_OK then
            Refresh_Zones;
            ZV.Set_Notice (V, (if Was_Frozen then "Resumed " else "Paused ") & Lbl & ".");
            Push_Audit_Line
              (CuBit.Monotonic.Milliseconds, 2,
               "zones.app: " & (if Was_Frozen then "resumed " else "paused ") & Lbl);
         else
            ZV.Set_Notice (V, "procmgr refused Pause/Resume on " & Lbl & ".");
         end if;
      end;
   end Execute_Toggle_Freeze;

   procedure Open_Wipe_Confirm_Modal is
   begin
      if V.Has_Control and then ZV.Selected_Zone_Valid (V)
        and then not M.Is_System_Zone (V.Zones (V.Selected_Idx))
      then
         V.Wipe_Target_Word := V.Zones (V.Selected_Idx).Domain_Word;
         Copy_Text (V.Wipe_Target_Label, V.Wipe_Target_Len, ZV.Zone_Label_Of (V, V.Selected_Idx));
         V.Active_Modal := ZV.Wipe_Confirm_Modal;
      end if;
   end Open_Wipe_Confirm_Modal;

   procedure Execute_Wipe_Zone is
      Target_Word : constant Unsigned_64 := V.Wipe_Target_Word;
      Lbl         : constant String :=
        (if V.Wipe_Target_Len > 0 then V.Wipe_Target_Label (1 .. V.Wipe_Target_Len) else "Zone");
   begin
      V.Active_Modal := ZV.No_Modal;
      V.Wipe_Target_Word := 0;
      V.Wipe_Target_Len := 0;
      if not V.Has_Control or else Target_Word = 0 or else Target_Word = DI.To_Word (DI.System_Domain) then
         return;
      end if;
      declare
         Msg : Message := DCI.To_Message (DCA.Encode_Domain_Target (DCA.Op_Domain_Revoke, DI.From_Word (Target_Word)));
         Tag : constant MessageTag := HIPC.Call (Control_Endpoint, Msg, Deadline_After (2_000));
      begin
         if Tag /= NULL_TAG and then Tag.label = DCA.Reply_Broker_OK then
            if V.Selected_Word = Target_Word then
               V.Selected_Word := 0;
            end if;
            Refresh_Zones;
            V.Auto_Fit_Pending := True;
            ZV.Set_Notice (V, "Removed Trust Zone """ & Lbl & """.");
            Push_Audit_Line (CuBit.Monotonic.Milliseconds, 3, "zones.app: removed Trust Zone " & Lbl);
         else
            ZV.Set_Notice (V, "procmgr refused Remove on " & Lbl & ".");
         end if;
      end;
   end Execute_Wipe_Zone;

   procedure Copy_Selected_Config (Win_Arg : CuBit.UI.App.Window) is
      Outcome : CuBit.UI.Clipboard.Outcome;
   begin
      if not ZV.Selected_Zone_Valid (V) then
         ZV.Set_Notice (V, "Select a zone to copy its declarative config.");
         return;
      end if;
      CuBit.UI.Clipboard.Copy_Text
        (CuBit.UI.App.Surface_ID (Win_Arg),
         ZV.Format_Zone_CCL (V, V.Selected_Idx),
         CuBit.UI.Clipboard.Ordinary,
         Outcome);
      if Outcome = CuBit.UI.Clipboard.Done then
         ZV.Set_Notice (V, "Copied declarative config for """ & ZV.Zone_Label_Of (V, V.Selected_Idx) & """.");
      else
         ZV.Set_Notice (V, "Clipboard copy: " & CuBit.UI.Clipboard.Image (Outcome));
      end if;
   end Copy_Selected_Config;

   procedure Zoom_Center (Step : Integer) is
   begin
      if V.Current_View = ZV.Floorplan_View then
         NG.Zoom_At (V.Graph_View, V.Last_Canvas_R,
                     V.Last_Canvas_R.x + V.Last_Canvas_R.w / 2,
                     V.Last_Canvas_R.y + V.Last_Canvas_R.h / 2, Step);
      end if;
   end Zoom_Center;

   procedure Toggle_Audit_Drawer is
   begin
      V.Audit_Open := not V.Audit_Open;
      V.Auto_Fit_Pending := True;
      if V.Audit_Open then
         Poll_Audit_Log;
      end if;
   end Toggle_Audit_Drawer;

   procedure Select_Zone_Idx (Idx : Natural) is
   begin
      if Idx in 1 .. V.Zone_Count then
         V.Selected_Idx := Idx;
         V.Selected_Word := V.Zones (Idx).Domain_Word;
      end if;
   end Select_Zone_Idx;

   procedure Execute_Menu_Command
     (Win_Arg : CuBit.UI.App.Window;
      Cmd     : Natural;
      Running : in out Boolean)
   is
   begin
      case Cmd is
         when ZV.CMD_NEW_ROOM     => Open_New_Zone_Modal;
         when ZV.CMD_PAUSE_RESUME => Execute_Toggle_Freeze;
         when ZV.CMD_REMOVE_ROOM  => Open_Wipe_Confirm_Modal;
         when ZV.CMD_COPY_CONFIG  => Copy_Selected_Config (Win_Arg);
         when ZV.CMD_REFRESH      =>
            Refresh_Zones;
            Poll_Audit_Log;
            ZV.Set_Notice (V, "Refreshed " & M.Format_Natural (V.Zone_Count) & " zones.");
         when ZV.CMD_CLOSE_APP    => Running := False;
         when ZV.CMD_VIEW_MAP     => V.Current_View := ZV.Floorplan_View;
         when ZV.CMD_VIEW_LIST    => V.Current_View := ZV.Tree_View;
         when ZV.CMD_VIEW_CONFIG  => V.Current_View := ZV.CCL_View;
         when ZV.CMD_TOGGLE_VENN  => V.Show_Venn := not V.Show_Venn;
         when ZV.CMD_TOGGLE_AUDIT => Toggle_Audit_Drawer;
         when ZV.CMD_VIEW_DETAILS =>
            if ZV.Selected_Zone_Valid (V) then
               V.Active_Modal := ZV.Details_Modal;
            end if;
         when ZV.CMD_ZOOM_IN      => Zoom_Center (NG.Zoom_Step);
         when ZV.CMD_ZOOM_OUT     => Zoom_Center (-NG.Zoom_Step);
         when ZV.CMD_ZOOM_FIT     =>
            if V.Current_View = ZV.Floorplan_View then
               ZV.Fit_Canvas_To_World (V, V.Last_Canvas_R);
            end if;
         when ZV.CMD_TIDY_MAP     =>
            if V.Current_View = ZV.Floorplan_View then
               Reset_Tidy_Layout;
               ZV.Set_Notice (V, "Arranged zones.");
            end if;
         when others              => null;
      end case;
   end Execute_Menu_Command;

   procedure Render
     (Win_Arg : in out CuBit.UI.App.Window;
      Damage  : CuBit.UI.Rect)
   is
      pragma Unreferenced (Damage);
   begin
      CuBit.UI.State.Begin_Frame (UI);
      ZV.Render
        (V,
         CuBit.UI.App.Canvas (Win_Arg),
         UI,
         Controls,
         CuBit.UI.App.Full_Rect (Win_Arg),
         CuBit.UI.Current_Theme);
      CuBit.UI.State.Finish_Frame (UI);
   end Render;

   procedure Dispatch_Menu_Pointer
     (Win_Arg : CuBit.UI.App.Window;
      Hit_Id  : CuBit.UI.Controls.Control_ID;
      Kind    : CuBit.UI.Controls.Pointer_Action;
      Running : in out Boolean;
      Handled : out Boolean)
   is
      Cmd : Natural := 0;
   begin
      Menus.Handle_Pointer
        (V.Menu_St, ZV.Build_Menu_Model (V), Controls, ZV.MENU_ID_BASE, Hit_Id, Kind, Cmd, Handled);
      if Handled and then Cmd /= 0 then
         Execute_Menu_Command (Win_Arg, Cmd, Running);
      end if;
   end Dispatch_Menu_Pointer;

   procedure Handle_Event
     (Win_Arg : in out CuBit.UI.App.Window;
      Event   : CuBit.UI.App.Input_Event;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      Hit      : CuBit.UI.Controls.Control_ID;
      Menu_Hit : Boolean;
   begin
      if Event.kind = CuBit.UI.Input.INPUT_CLOSE_REQUEST then
         Running := False;
         return;
      end if;

      if MD.Is_Open (V.Help_Dialog) then
         if Event.kind = CuBit.UI.App.INPUT_KEY_DOWN then
            declare
               Ans : MD.Answer;
            begin
               MD.Handle_Key (V.Help_Dialog, CuBit.UI.Input.Chord_Of (Event), Ans);
               pragma Unreferenced (Ans);
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
            end;
         elsif Event.kind = CuBit.UI.App.INPUT_POINTER_DOWN then
            declare
               Ans : MD.Answer;
            begin
               MD.Handle_Pointer
                 (V.Help_Dialog, CuBit.UI.Controls.Pointer_Press,
                  CuBit.UI.Input.Pointer_X (Event), CuBit.UI.Input.Pointer_Y (Event), Ans);
               pragma Unreferenced (Ans);
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
            end;
         elsif Event.kind = CuBit.UI.App.INPUT_POINTER_UP then
            declare
               Ans : MD.Answer;
            begin
               MD.Handle_Pointer
                 (V.Help_Dialog, CuBit.UI.Controls.Pointer_Release,
                  CuBit.UI.Input.Pointer_X (Event), CuBit.UI.Input.Pointer_Y (Event), Ans);
               pragma Unreferenced (Ans);
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
            end;
         elsif Event.kind = CuBit.UI.App.INPUT_POINTER_MOVE then
            declare
               Ans : MD.Answer;
            begin
               MD.Handle_Pointer
                 (V.Help_Dialog, CuBit.UI.Controls.Pointer_Move,
                  CuBit.UI.Input.Pointer_X (Event), CuBit.UI.Input.Pointer_Y (Event), Ans);
               pragma Unreferenced (Ans);
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
            end;
         end if;
         return;
      end if;

      if Event.kind = CuBit.UI.App.INPUT_TEXT and then V.Active_Modal = ZV.New_Zone_Modal then
         if Swallow_Next_Text then
            Swallow_Next_Text := False;
            return;
         end if;
         if Event.payload0 in 32 .. 126 then
            declare
               Changed : Boolean := False;
               Ch      : constant Character := Character'Val (Event.payload0);
            begin
               case V.Modal_Focus is
                  when ZV.Focus_Name =>
                     ZV.Name_Edits.Insert (V.Modal_Name, [1 => Ch], Changed);
                  when ZV.Focus_Subpath =>
                     ZV.Subpath_Edits.Insert (V.Modal_Subpath, [1 => Ch], Changed);
                  when ZV.Focus_Port =>
                     if Ch in '0' .. '9' | '-' then
                        ZV.Port_Edits.Insert (V.Modal_Port, [1 => Ch], Changed);
                     end if;
               end case;
               if Changed then
                  Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
               end if;
            end;
         end if;
         return;
      end if;

      if Event.kind = CuBit.UI.App.INPUT_KEY_UP then
         declare
            Was_Cues : constant Boolean := Menus.Cues_Shown (V.Menu_St);
         begin
            Menus.Set_Alt_Held (V.Menu_St, CuBit.UI.Input.Modifiers_Of (Event) (Keys.Alt));
            if Menus.Cues_Shown (V.Menu_St) /= Was_Cues then
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
            end if;
         end;
         return;
      end if;

      if Event.kind = CuBit.UI.App.INPUT_KEY_DOWN then
         declare
            Pressed : constant Keys.Key := CuBit.UI.Input.Key_Of (Event);
            Chord   : constant Keys.Chord := CuBit.UI.Input.Chord_Of (Event);
            Changed : Boolean;
            Tip_Dmg : CuBit.UI.Rect;
         begin
            Tips.Dismiss (V.Tip_St, Tip_Dmg);
            Menus.Set_Alt_Held (V.Menu_St, Chord.Modifiers (Keys.Alt));
            if not CuBit.UI.Is_Empty (Tip_Dmg) then
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
            end if;
            if V.Active_Modal = ZV.New_Zone_Modal then
               declare
                  Shift_Held : constant Boolean := Chord.Modifiers (Keys.Shift);
                  Ctrl_Held  : constant Boolean := Chord.Modifiers (Keys.Ctrl);
                  Can_Sub_F  : constant Boolean :=
                    V.Modal_Subdomain and then ZV.Selected_Zone_Valid (V)
                    and then not M.Is_System_Zone (V.Zones (V.Selected_Idx))
                    and then V.Zones (V.Selected_Idx).Subdomain_Budget > 0;
                  Can_Port_F : constant Boolean := V.Modal_Net_Mode /= 0;
               begin
                  if Pressed = Keys.Tab then
                     if Shift_Held then
                        case V.Modal_Focus is
                           when ZV.Focus_Name    => V.Modal_Focus := (if Can_Sub_F then ZV.Focus_Subpath elsif Can_Port_F then ZV.Focus_Port else ZV.Focus_Name);
                           when ZV.Focus_Port    => V.Modal_Focus := ZV.Focus_Name;
                           when ZV.Focus_Subpath => V.Modal_Focus := (if Can_Port_F then ZV.Focus_Port else ZV.Focus_Name);
                        end case;
                     else
                        case V.Modal_Focus is
                           when ZV.Focus_Name    => V.Modal_Focus := (if Can_Port_F then ZV.Focus_Port elsif Can_Sub_F then ZV.Focus_Subpath else ZV.Focus_Name);
                           when ZV.Focus_Port    => V.Modal_Focus := (if Can_Sub_F then ZV.Focus_Subpath else ZV.Focus_Name);
                           when ZV.Focus_Subpath => V.Modal_Focus := ZV.Focus_Name;
                        end case;
                     end if;
                  elsif Ctrl_Held and then Pressed = Keys.A then
                     case V.Modal_Focus is
                        when ZV.Focus_Name    => ZV.Name_Edits.Select_All (V.Modal_Name);
                        when ZV.Focus_Subpath => ZV.Subpath_Edits.Select_All (V.Modal_Subpath);
                        when ZV.Focus_Port    => ZV.Port_Edits.Select_All (V.Modal_Port);
                     end case;
                  else
                     case Pressed is
                        when Keys.Escape    => V.Active_Modal := ZV.No_Modal;
                        when Keys.Enter     => Execute_Create_Zone;
                        when Keys.Backspace =>
                           case V.Modal_Focus is
                              when ZV.Focus_Name    => ZV.Name_Edits.Backspace (V.Modal_Name, Changed);
                              when ZV.Focus_Subpath => ZV.Subpath_Edits.Backspace (V.Modal_Subpath, Changed);
                              when ZV.Focus_Port    => ZV.Port_Edits.Backspace (V.Modal_Port, Changed);
                           end case;
                        when Keys.Delete    =>
                           case V.Modal_Focus is
                              when ZV.Focus_Name    => ZV.Name_Edits.Delete_Forward (V.Modal_Name, Changed);
                              when ZV.Focus_Subpath => ZV.Subpath_Edits.Delete_Forward (V.Modal_Subpath, Changed);
                              when ZV.Focus_Port    => ZV.Port_Edits.Delete_Forward (V.Modal_Port, Changed);
                           end case;
                        when Keys.Left      =>
                           case V.Modal_Focus is
                              when ZV.Focus_Name =>
                                 ZV.Name_Edits.Move (V.Modal_Name, (if Ctrl_Held then ZV.Name_Edits.Move_Word_Left else ZV.Name_Edits.Move_Left), Extend_Selection => Shift_Held);
                              when ZV.Focus_Subpath =>
                                 ZV.Subpath_Edits.Move (V.Modal_Subpath, (if Ctrl_Held then ZV.Subpath_Edits.Move_Word_Left else ZV.Subpath_Edits.Move_Left), Extend_Selection => Shift_Held);
                              when ZV.Focus_Port =>
                                 ZV.Port_Edits.Move (V.Modal_Port, (if Ctrl_Held then ZV.Port_Edits.Move_Word_Left else ZV.Port_Edits.Move_Left), Extend_Selection => Shift_Held);
                           end case;
                        when Keys.Right     =>
                           case V.Modal_Focus is
                              when ZV.Focus_Name =>
                                 ZV.Name_Edits.Move (V.Modal_Name, (if Ctrl_Held then ZV.Name_Edits.Move_Word_Right else ZV.Name_Edits.Move_Right), Extend_Selection => Shift_Held);
                              when ZV.Focus_Subpath =>
                                 ZV.Subpath_Edits.Move (V.Modal_Subpath, (if Ctrl_Held then ZV.Subpath_Edits.Move_Word_Right else ZV.Subpath_Edits.Move_Right), Extend_Selection => Shift_Held);
                              when ZV.Focus_Port =>
                                 ZV.Port_Edits.Move (V.Modal_Port, (if Ctrl_Held then ZV.Port_Edits.Move_Word_Right else ZV.Port_Edits.Move_Right), Extend_Selection => Shift_Held);
                           end case;
                        when Keys.Home      =>
                           case V.Modal_Focus is
                              when ZV.Focus_Name    => ZV.Name_Edits.Move (V.Modal_Name, ZV.Name_Edits.Move_Start, Extend_Selection => Shift_Held);
                              when ZV.Focus_Subpath => ZV.Subpath_Edits.Move (V.Modal_Subpath, ZV.Subpath_Edits.Move_Start, Extend_Selection => Shift_Held);
                              when ZV.Focus_Port    => ZV.Port_Edits.Move (V.Modal_Port, ZV.Port_Edits.Move_Start, Extend_Selection => Shift_Held);
                           end case;
                        when Keys.End_Key   =>
                           case V.Modal_Focus is
                              when ZV.Focus_Name    => ZV.Name_Edits.Move (V.Modal_Name, ZV.Name_Edits.Move_End, Extend_Selection => Shift_Held);
                              when ZV.Focus_Subpath => ZV.Subpath_Edits.Move (V.Modal_Subpath, ZV.Subpath_Edits.Move_End, Extend_Selection => Shift_Held);
                              when ZV.Focus_Port    => ZV.Port_Edits.Move (V.Modal_Port, ZV.Port_Edits.Move_End, Extend_Selection => Shift_Held);
                           end case;
                        when others         => return;
                     end case;
                  end if;
                  Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
               end;
               return;
            elsif V.Active_Modal = ZV.Wipe_Confirm_Modal then
               if Pressed = Keys.Escape then
                  V.Active_Modal := ZV.No_Modal;
               elsif Pressed = Keys.Enter then
                  Execute_Wipe_Zone;
               else
                  return;
               end if;
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
               return;
            elsif V.Active_Modal = ZV.Details_Modal then
               if Pressed in Keys.Escape | Keys.Enter | Keys.D then
                  V.Active_Modal := ZV.No_Modal;
               elsif Pressed = Keys.A then
                  V.Active_Modal := ZV.No_Modal;
                  Toggle_Audit_Drawer;
               else
                  return;
               end if;
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
               return;
            end if;

            declare
               Menu_Cmd : Natural := 0;
            begin
               Menus.Handle_Chord (V.Menu_St, ZV.Build_Menu_Model (V), Chord, Menu_Cmd, Menu_Hit);
               if Menu_Hit then
                  if Menu_Cmd /= 0 then
                     Execute_Menu_Command (Win_Arg, Menu_Cmd, Running);
                  end if;
                  Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
                  return;
               end if;
            end;

            if CuBit.UI.Clipboard.Command_Of (Event) = Clipboard_Chords.Copy_Command
              and then ZV.Selected_Zone_Valid (V)
            then
               Copy_Selected_Config (Win_Arg);
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
               return;
            end if;

            case Pressed is
               when Keys.Escape            => Execute_Menu_Command (Win_Arg, ZV.CMD_CLOSE_APP, Running);
               when Keys.Up | Keys.Left    => Step_Selection (-1);
               when Keys.Down | Keys.Right => Step_Selection (1);
               when Keys.F | Keys.M        => Execute_Menu_Command (Win_Arg, ZV.CMD_VIEW_MAP, Running);
               when Keys.T                 => Execute_Menu_Command (Win_Arg, ZV.CMD_VIEW_LIST, Running);
               when Keys.C                 => Execute_Menu_Command (Win_Arg, ZV.CMD_VIEW_CONFIG, Running);
               when Keys.D                 => Execute_Menu_Command (Win_Arg, ZV.CMD_VIEW_DETAILS, Running);
               when Keys.A                 => Execute_Menu_Command (Win_Arg, ZV.CMD_TOGGLE_AUDIT, Running);
               when Keys.N                 =>
                  Execute_Menu_Command (Win_Arg, ZV.CMD_NEW_ROOM, Running);
                  if V.Active_Modal = ZV.New_Zone_Modal then
                     Swallow_Next_Text := True;
                  end if;
               when Keys.P                 => Execute_Menu_Command (Win_Arg, ZV.CMD_PAUSE_RESUME, Running);
               when Keys.Delete            =>
                  if V.Has_Control and then ZV.Selected_Zone_Valid (V)
                    and then not M.Is_System_Zone (V.Zones (V.Selected_Idx))
                  then
                     Execute_Menu_Command (Win_Arg, ZV.CMD_REMOVE_ROOM, Running);
                  else
                     ZV.Set_Notice (V, "Select a removable zone first.");
                  end if;
               when Keys.F5                => Execute_Menu_Command (Win_Arg, ZV.CMD_REFRESH, Running);
               when Keys.Equals | Keys.Keypad_Plus  => Execute_Menu_Command (Win_Arg, ZV.CMD_ZOOM_IN, Running);
               when Keys.Minus  | Keys.Keypad_Minus => Execute_Menu_Command (Win_Arg, ZV.CMD_ZOOM_OUT, Running);
               when Keys.Digit_0 | Keys.Keypad_0    => Execute_Menu_Command (Win_Arg, ZV.CMD_ZOOM_FIT, Running);
               when others => return;
            end case;
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         end;

      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_WHEEL
        and then V.Current_View = ZV.Floorplan_View and then V.Active_Modal = ZV.No_Modal
      then
         declare
            Delta_Y : constant Integer := CuBit.UI.App.Pointer_Wheel_Delta (Event);
            In_Canv : constant Boolean :=
              Last_Pointer_X >= V.Last_Canvas_R.x and then Last_Pointer_X < V.Last_Canvas_R.x + V.Last_Canvas_R.w
              and then Last_Pointer_Y >= V.Last_Canvas_R.y and then Last_Pointer_Y < V.Last_Canvas_R.y + V.Last_Canvas_R.h;
            CX : constant Natural := (if In_Canv then Last_Pointer_X else V.Last_Canvas_R.x + V.Last_Canvas_R.w / 2);
            CY : constant Natural := (if In_Canv then Last_Pointer_Y else V.Last_Canvas_R.y + V.Last_Canvas_R.h / 2);
         begin
            if Delta_Y /= 0 then
               NG.Zoom_At (V.Graph_View, V.Last_Canvas_R, CX, CY, (if Delta_Y > 0 then NG.Zoom_Step else -NG.Zoom_Step));
            end if;
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         end;

      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_DOWN then
         declare
            PX      : constant Natural := CuBit.UI.Input.Pointer_X (Event);
            PY      : constant Natural := CuBit.UI.Input.Pointer_Y (Event);
            Tip_Dmg : CuBit.UI.Rect;
            Part    : CW.Picker_Part;
            Sw_Idx  : Natural;
            Changed : Boolean;
         begin
            Last_Pointer_X := PX;
            Last_Pointer_Y := PY;
            if V.Active_Modal = ZV.New_Zone_Modal then
               Hit := CuBit.UI.Controls.Hit (Controls, PX, PY);
               if Hit = ZV.CTL_MODAL_NAME then
                  V.Modal_Focus := ZV.Focus_Name;
                  Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
                  return;
               elsif Hit = ZV.CTL_MODAL_SUBPATH then
                  V.Modal_Focus := ZV.Focus_Subpath;
                  Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
                  return;
               elsif Hit = ZV.CTL_MODAL_PORT then
                  V.Modal_Focus := ZV.Focus_Port;
                  Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
                  return;
               end if;
               CW.Hit_Test (V.Last_Wheel_R, PX, PY, Part, Sw_Idx);
               if Part = CW.Part_Swatch and then Sw_Idx in 1 .. 6 then
                  CW.RGB_To_HSV (CW.Default_Presets (Sw_Idx), V.Modal_Hue, V.Modal_Sat, V.Modal_Val);
                  Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
               elsif Part in CW.Part_Wheel | CW.Part_Value_Bar then
                  Color_Drag_Part := Part;
                  CW.Apply_Pointer (V.Last_Wheel_R, Part, PX, PY, V.Modal_Hue, V.Modal_Sat, V.Modal_Val, Changed);
                  if Changed then
                     Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
                  end if;
               end if;
               return;
            elsif V.Active_Modal /= ZV.No_Modal then
               return;
            end if;

            Tips.Dismiss (V.Tip_St, Tip_Dmg);
            Hit := CuBit.UI.Controls.Hit (Controls, PX, PY);
            Dispatch_Menu_Pointer (Win_Arg, Hit, CuBit.UI.Controls.Pointer_Press, Running, Menu_Hit);
            if Menu_Hit then
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
               return;
            end if;
            if Hit /= CuBit.UI.Controls.NO_CONTROL then
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
            end if;

            if V.Current_View = ZV.Floorplan_View
              and then PX >= V.Last_Canvas_R.x and then PX < V.Last_Canvas_R.x + V.Last_Canvas_R.w
              and then PY >= V.Last_Canvas_R.y and then PY < V.Last_Canvas_R.y + V.Last_Canvas_R.h
            then
               Drag_Start_SX := Integer (PX);
               Drag_Start_SY := Integer (PY);
               Drag_Moved := False;
               if Hit >= ZV.CTL_ROOM_FIRST and then Hit < ZV.CTL_ROOM_FIRST + CuBit.UI.Controls.Control_ID (M.Max_Zones) then
                  declare
                     Idx : constant Natural := Natural (Hit - ZV.CTL_ROOM_FIRST) + 1;
                  begin
                     if Idx <= V.Zone_Count then
                        Select_Zone_Idx (Idx);
                        Drag_Mode := Drag_Node;
                        Drag_Node_Idx := Idx;
                        Drag_Orig_X := Integer (V.Node_Pos (Idx).X);
                        Drag_Orig_Y := Integer (V.Node_Pos (Idx).Y);
                        Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
                     end if;
                  end;
               else
                  Drag_Mode := Drag_Pan;
                  Drag_Orig_X := V.Graph_View.Pan_X;
                  Drag_Orig_Y := V.Graph_View.Pan_Y;
               end if;
            end if;
         end;

      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_MOVE then
         declare
            PX_Nat  : constant Natural := CuBit.UI.Input.Pointer_X (Event);
            PY_Nat  : constant Natural := CuBit.UI.Input.Pointer_Y (Event);
            Tip_Dmg : CuBit.UI.Rect;
         begin
            Last_Pointer_X := PX_Nat;
            Last_Pointer_Y := PY_Nat;
            if V.Active_Modal = ZV.No_Modal then
               Hit := CuBit.UI.Controls.Hit (Controls, PX_Nat, PY_Nat);
               declare
                  Old_Hot  : constant Natural := Menus.Hot_Title (V.Menu_St);
                  Old_Sel  : constant Natural := Menus.Selected_Item (V.Menu_St);
                  Old_Open : constant Natural := Menus.Open_Menu (V.Menu_St);
               begin
                  Dispatch_Menu_Pointer (Win_Arg, Hit, CuBit.UI.Controls.Pointer_Move, Running, Menu_Hit);
                  if Menu_Hit or else Menus.Hot_Title (V.Menu_St) /= Old_Hot
                    or else Menus.Selected_Item (V.Menu_St) /= Old_Sel
                    or else Menus.Open_Menu (V.Menu_St) /= Old_Open
                  then
                     Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
                  end if;
               end;
               if Hit /= V.Hot_Ctl then
                  V.Hot_Ctl := Hit;
                  Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
               end if;
               if not Menus.Is_Open (V.Menu_St) and then Drag_Mode = Drag_None then
                  Tips.Pointer_At (V.Tip_St, V.Tip_Table, Controls, PX_Nat, PY_Nat, CuBit.Monotonic.Milliseconds, Tip_Dmg);
                  if not CuBit.UI.Is_Empty (Tip_Dmg) then
                     Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
                  end if;
               end if;
            elsif V.Active_Modal = ZV.New_Zone_Modal and then Color_Drag_Part = CW.Part_None then
               Tips.Pointer_At (V.Tip_St, V.Tip_Table, Controls, PX_Nat, PY_Nat, CuBit.Monotonic.Milliseconds, Tip_Dmg);
               if not CuBit.UI.Is_Empty (Tip_Dmg) then
                  Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
               end if;
            end if;
            if V.Active_Modal = ZV.New_Zone_Modal and then Color_Drag_Part /= CW.Part_None then
               declare
                  Changed : Boolean;
               begin
                  CW.Apply_Pointer (V.Last_Wheel_R, Color_Drag_Part, PX_Nat, PY_Nat, V.Modal_Hue, V.Modal_Sat, V.Modal_Val, Changed);
                  if Changed then
                     Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
                  end if;
               end;
            elsif Drag_Mode /= Drag_None then
               declare
                  DX : constant Integer := Integer (PX_Nat) - Drag_Start_SX;
                  DY : constant Integer := Integer (PY_Nat) - Drag_Start_SY;
               begin
                  if abs DX > 2 or else abs DY > 2 then
                     Drag_Moved := True;
                  end if;
                  if Drag_Mode = Drag_Pan then
                     V.Graph_View.Pan_X := Drag_Orig_X + DX;
                     V.Graph_View.Pan_Y := Drag_Orig_Y + DY;
                     Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
                  elsif Drag_Mode = Drag_Node and then Drag_Node_Idx in 1 .. V.Zone_Count then
                     V.Node_Pos (Drag_Node_Idx).X :=
                       M.World_Coord (Integer'Max (-10_000, Integer'Min (10_000, Drag_Orig_X + (DX * 100) / Integer (V.Graph_View.Zoom))));
                     V.Node_Pos (Drag_Node_Idx).Y :=
                       M.World_Coord (Integer'Max (-10_000, Integer'Min (10_000, Drag_Orig_Y + (DY * 100) / Integer (V.Graph_View.Zoom))));
                     M.Compute_Venn_Boundaries (V.Zones, V.Node_Pos, V.Zone_Count, V.Venn_Bounds);
                     Save_Dragged_Positions;
                     Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
                  end if;
               end;
            end if;
         end;

      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_UP then
         if Color_Drag_Part /= CW.Part_None then
            Color_Drag_Part := CW.Part_None;
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
            return;
         end if;
         if Drag_Mode /= Drag_None then
            Drag_Mode := Drag_None;
            if Drag_Moved then
               Drag_Moved := False;
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
               return;
            end if;
         end if;
         Hit := CuBit.UI.Controls.Hit (Controls, CuBit.UI.Input.Pointer_X (Event), CuBit.UI.Input.Pointer_Y (Event));
         if V.Active_Modal = ZV.No_Modal then
            Dispatch_Menu_Pointer (Win_Arg, Hit, CuBit.UI.Controls.Pointer_Release, Running, Menu_Hit);
            if Menu_Hit then
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
               return;
            end if;
         else
            if CuBit.UI.Controls.Take_Activated (Controls, Hit) then
               if Hit = ZV.CTL_HELP_ISOLATION then
                  V.Activate_Help_ID := Hit;
               elsif V.Active_Modal = ZV.New_Zone_Modal then
                  if Hit = ZV.CTL_MODAL_CREATE then Execute_Create_Zone;
                  elsif Hit = ZV.CTL_MODAL_CANCEL then V.Active_Modal := ZV.No_Modal;
                  elsif Hit = ZV.CTL_MODAL_NET_OFF then V.Modal_Net_Mode := 0;
                  elsif Hit = ZV.CTL_MODAL_NET_WEB then V.Modal_Net_Mode := 1;
                  elsif Hit = ZV.CTL_MODAL_NET_LAN then V.Modal_Net_Mode := 2;
                  elsif Hit = ZV.CTL_MODAL_ROLE_USR then V.Modal_Principal := DCA.Principal_Standard_User;
                  elsif Hit = ZV.CTL_MODAL_ROLE_ADM then V.Modal_Principal := DCA.Principal_Admin_User;
                  elsif Hit = ZV.CTL_MODAL_ROLE_AGT then V.Modal_Principal := DCA.Principal_Autonomous_Agent;
                  elsif Hit = ZV.CTL_MODAL_ROLE_GST then V.Modal_Principal := DCA.Principal_Ephemeral_Guest;
                  elsif Hit = ZV.CTL_MODAL_SHIELD then V.Modal_Shielded := not V.Modal_Shielded;
                  elsif Hit = ZV.CTL_MODAL_EPHEM then V.Modal_Ephemeral := not V.Modal_Ephemeral;
                  elsif Hit = ZV.CTL_MODAL_HWKEY then V.Modal_HWKey := not V.Modal_HWKey;
                  elsif Hit = ZV.CTL_MODAL_HEADLESS then V.Modal_Headless := not V.Modal_Headless;
                  elsif Hit = ZV.CTL_MODAL_READONLY then V.Modal_Read_Only := not V.Modal_Read_Only;
                  elsif Hit = ZV.CTL_MODAL_SUBDOM then V.Modal_Subdomain := not V.Modal_Subdomain;
                  elsif Hit >= ZV.CTL_TMPL_FIRST
                    and then Hit <= ZV.CTL_TMPL_FIRST + CuBit.UI.Controls.Control_ID (M.Max_Templates)
                  then
                     Apply_Template_To_Modal (Natural (Hit - ZV.CTL_TMPL_FIRST));
                  end if;
               elsif V.Active_Modal = ZV.Wipe_Confirm_Modal then
                  if Hit = ZV.CTL_WIPE_CONFIRM then Execute_Wipe_Zone;
                  elsif Hit = ZV.CTL_WIPE_CANCEL then V.Active_Modal := ZV.No_Modal;
                  end if;
               elsif V.Active_Modal = ZV.Details_Modal then
                  if Hit = ZV.CTL_DETAILS_CLOSE then V.Active_Modal := ZV.No_Modal;
                  elsif Hit = ZV.CTL_DETAILS_AUDIT then
                     V.Active_Modal := ZV.No_Modal;
                     Toggle_Audit_Drawer;
                  end if;
               end if;
            end if;
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
            return;
         end if;

         if Hit = ZV.CTL_AUDIT_FILTER and then CuBit.UI.Controls.Take_Activated (Controls, Hit) then
            V.Audit_Trust_Only := not V.Audit_Trust_Only;
         elsif Hit in ZV.CTL_HELP_ZONES | ZV.CTL_HELP_BOUNDS | ZV.CTL_HELP_CLI
           and then CuBit.UI.Controls.Take_Activated (Controls, Hit)
         then
            V.Activate_Help_ID := Hit;
         elsif Hit >= ZV.CTL_TREE_FIRST and then Hit < ZV.CTL_TREE_FIRST + CuBit.UI.Controls.Control_ID (M.Max_Zones) then
            Select_Zone_Idx (Natural (Hit - ZV.CTL_TREE_FIRST) + 1);
         elsif Hit >= ZV.CTL_ROOM_FIRST and then Hit < ZV.CTL_ROOM_FIRST + CuBit.UI.Controls.Control_ID (M.Max_Zones) then
            Select_Zone_Idx (Natural (Hit - ZV.CTL_ROOM_FIRST) + 1);
         elsif CuBit.UI.Controls.Take_Activated (Controls, Hit) then
            declare
               Cmd : constant Natural :=
                 (case Hit is
                     when ZV.CTL_NEW_ZONE       => ZV.CMD_NEW_ROOM,
                     when ZV.CTL_REFRESH        => ZV.CMD_REFRESH,
                     when ZV.CTL_AUDIT_TOGGLE   => ZV.CMD_TOGGLE_AUDIT,
                     when ZV.CTL_COPY_CCL | ZV.CTL_COPY_CCL_HDR => ZV.CMD_COPY_CONFIG,
                     when ZV.CTL_ZOOM_OUT       => ZV.CMD_ZOOM_OUT,
                     when ZV.CTL_ZOOM_IN        => ZV.CMD_ZOOM_IN,
                     when ZV.CTL_ZOOM_FIT       => ZV.CMD_ZOOM_FIT,
                     when ZV.CTL_TIDY           => ZV.CMD_TIDY_MAP,
                     when ZV.CTL_TOGGLE_VENN    => ZV.CMD_TOGGLE_VENN,
                     when ZV.CTL_VIEW_DETAILS   => ZV.CMD_VIEW_DETAILS,
                     when ZV.CTL_VIEW_FLOORPLAN => ZV.CMD_VIEW_MAP,
                     when ZV.CTL_VIEW_TREE      => ZV.CMD_VIEW_LIST,
                     when ZV.CTL_VIEW_CCL       => ZV.CMD_VIEW_CONFIG,
                     when ZV.CTL_PAUSE_RESUME   => ZV.CMD_PAUSE_RESUME,
                     when ZV.CTL_WIPE_ZONE      => ZV.CMD_REMOVE_ROOM,
                     when others                => 0);
            begin
               if Cmd /= 0 then
                  Execute_Menu_Command (Win_Arg, Cmd, Running);
               end if;
            end;
         end if;
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;
   end Handle_Event;

   function Next_Deadline return Unsigned_64 is
      Tip_Due : constant Unsigned_64 := Tips.Next_Deadline (V.Tip_St);
   begin
      if Tip_Due /= 0 and then Tip_Due < Next_Poll_Ms then
         return Tip_Due;
      end if;
      return Next_Poll_Ms;
   end Next_Deadline;

   procedure On_Deadline
     (Win_Arg : in out CuBit.UI.App.Window;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      pragma Unreferenced (Running);
      Now_Ms  : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Tip_Dmg : CuBit.UI.Rect;
   begin
      Tips.Tick (V.Tip_St, V.Tip_Table, Now_Ms, Tip_Dmg);
      if not CuBit.UI.Is_Empty (Tip_Dmg) then
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;
      if Now_Ms >= Next_Poll_Ms then
         Refresh_Zones;
         if V.Audit_Open then
            Poll_Audit_Log;
         end if;
         Next_Poll_Ms := Now_Ms + POLL_INTERVAL_MS;
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;
   end On_Deadline;

   procedure Run_UI is new CuBit.UI.App.Run
     (ui            => UI,
      controls      => Controls,
      Render        => Render,
      Handle_Event  => Handle_Event,
      Next_Deadline => Next_Deadline,
      On_Deadline   => On_Deadline,
      Activity_Wait => True);

   Announced    : Boolean;
   Open_Outcome : CuBit.UI.App.Open_Result;
   Win_Flags    : constant Unsigned_64 :=
     CuBit.UI.App.WINDOW_FLAG_DECORATED or
     CuBit.UI.App.WINDOW_FLAG_RESIZABLE or
     CuBit.UI.App.WINDOW_FLAG_MINIMIZABLE or
     CuBit.UI.App.WINDOW_FLAG_MAXIMIZABLE or
     CuBit.UI.App.WINDOW_FLAG_CLOSEABLE;
begin
   CuBit.Console_Route.Route_Named ("logstore");
   CuBit.Logging.Announce ("zones.app: started", Announced, Startup.Logstore);

   ZV.Initialize (V);
   declare
      DC_Opt : constant CuBit.Handles.Services.Process_Manager.Optional_Endpoint := Startup.Domain_Control;
      LO_Opt : constant CuBit.Handles.Services.Log_Observer.Optional_Endpoint := Startup.Log_Observer;
   begin
      V.Has_Control := DC_Opt.Present;
      if DC_Opt.Present then
         Control_Endpoint := CuBit.Handles.Services.Process_Manager.Handle (DC_Opt.Value);
      end if;
      Has_Observer := H.Valid (Startup.Process_Observer);
      V.Has_Log_Observer := LO_Opt.Present;
      Query_Endpoint := (if V.Has_Control then Control_Endpoint else Startup.Process_Observer);
   end;

   CuBit.Memory_Loans.Create_Mapped (1, Loan_Buf, Loan_Ready);
   Load_Trust_Config;
   Refresh_Zones;
   Poll_Audit_Log;
   ZV.Clear_Notice (V);
   Next_Poll_Ms := CuBit.Monotonic.Milliseconds + POLL_INTERVAL_MS;

   CuBit.UI.App.Open
     (Win, INITIAL_WIDTH, INITIAL_HEIGHT, Win_Flags, Open_Outcome,
      title            => "Zones",
      protected_frames => True,
      minimum_width    => MIN_WIDTH,
      minimum_height   => MIN_HEIGHT);
   if Open_Outcome not in CuBit.UI.App.Opened then
      CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Failure);
   end if;

   Run_UI (Win);
   CuBit.UI.App.Close (Win);
   CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Success);
end Main;
