------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Threadless adapter submitting snapshots.svc and builder-key IPC jobs to
--  Desktop_Async_Worker (Lane 1).
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Exceptions;
with Interfaces; use Interfaces;
with CuBit.Foundation.Contracts.Secrets;
with CuBit.Handles;
with CuBit.Messages;
with CuBit.Memory_Loans;
with CuBit.Secrets.Client;
with CuBit.Secrets_Protocol;
with CuBit.Snapshot_Client;
with CuBit.System_Facts;
with CuBit.UI.Trust_Chain_View;

package body Desktop_Snapshots is

   package AW  renames Desktop_Async_Worker;
   package CS  renames CuBit.Foundation.Contracts.Secrets;
   package SC  renames CuBit.Snapshot_Client;
   package Sec renames CuBit.Secrets.Client;
   package SP  renames CuBit.Secrets_Protocol;
   package DS  renames Desktop_Settings;
   use type DS.Snapshot_Action;
   use type Sec.Outcome_Kind;

   Handler_Registered : Boolean := False;
   Stopped            : Boolean := False;

   Secrets_Endpoint : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
   Last_Tick_Ms     : Unsigned_64 := 0;

   --  Worker-owned scratch buffer (only accessed by Step_Snapshots on Desktop_Async_Worker).
   Text_Buf : String (1 .. 4_096) := [others => ' '];

   --  Pending worker requests (protected by AW.Lock / AW.Unlock)
   Want_Refresh         : Boolean := False;
   Want_Sel             : Natural := 0;
   Want_Builder_Refresh : Boolean := False;
   Want_Builder_Init    : Boolean := False;
   Want_Tick            : Boolean := False;
   Tick_Prev_On         : Boolean := False;
   Pending_Action       : DS.Snapshot_Action := DS.Snap_No_Action;
   Action_Sel           : Natural := 0;
   Action_Cur           : Natural := 0;
   Action_Count         : Natural := 0;

   type Staged_Result is record
      Has_Update         : Boolean := False;
      Set_Try            : Boolean := False;
      Try_Active         : Boolean := False;
      Try_Seconds        : Natural := 0;
      Set_List           : Boolean := False;
      List_Text          : String (1 .. 4_096) := [others => ' '];
      List_Len           : Natural := 0;
      List_Current       : Natural := 0;
      Set_Detail         : Boolean := False;
      Detail_Title       : String (1 .. DS.Monitor_Text_Length) := [others => ' '];
      Detail_Title_Len   : Natural := 0;
      Detail_Text        : String (1 .. 4_096) := [others => ' '];
      Detail_Text_Len    : Natural := 0;
      Set_Feedback       : Boolean := False;
      Feedback           : DS.Monitor_Line;
      Set_Builder_Status : Boolean := False;
      Builder_Status     : DS.Monitor_Line;
   end record;

   Staged : Staged_Result;

   function Img (Value : Natural) return String is
      S : constant String := Value'Image;
   begin
      return S (S'First + 1 .. S'Last);
   end Img;

   function Img64 (Value : Unsigned_64) return String is
      S : constant String := Value'Image;
   begin
      return S (S'First + 1 .. S'Last);
   end Img64;

   function Suite_Label (Code : Unsigned_64) return String is
   begin
      for S in SP.Signature_Suite loop
         if Unsigned_64 (SP.Signature_Suite'Enum_Rep (S)) = Code then
            return SP.Suite_Name (S);
         end if;
      end loop;
      return "suite-" & Img64 (Code);
   end Suite_Label;

   function Digest_Label (Code : Unsigned_64) return String is
   begin
      if Code = Unsigned_64 (SP.Digest_Algorithm'Enum_Rep (SP.SHA_512)) then
         return "SHA-512";
      else
         return "SHA-384";
      end if;
   end Digest_Label;

   function Has_Pending_Locked return Boolean is
   begin
      return not Stopped
        and then (Pending_Action /= DS.Snap_No_Action
                  or else Want_Builder_Init
                  or else Want_Refresh
                  or else Want_Builder_Refresh
                  or else Want_Tick);
   end Has_Pending_Locked;

   procedure Set_Staged_Detail
     (Target : in out Staged_Result;
      Title  : String;
      Text   : String)
   is
      T_Len : constant Natural := Natural'Min (Title'Length, DS.Monitor_Text_Length);
      B_Len : constant Natural := Natural'Min (Text'Length, Target.Detail_Text'Length);
   begin
      Target.Set_Detail := True;
      Target.Detail_Title := [others => ' '];
      if T_Len > 0 then
         Target.Detail_Title (1 .. T_Len) := Title (Title'First .. Title'First + T_Len - 1);
      end if;
      Target.Detail_Title_Len := T_Len;
      Target.Detail_Text := [others => ' '];
      if B_Len > 0 then
         Target.Detail_Text (1 .. B_Len) := Text (Text'First .. Text'First + B_Len - 1);
      end if;
      Target.Detail_Text_Len := B_Len;
   end Set_Staged_Detail;

   procedure Merge_Staged_Locked (Local : Staged_Result) is
   begin
      if Local.Set_Try then
         Staged.Set_Try := True;
         Staged.Try_Active := Local.Try_Active;
         Staged.Try_Seconds := Local.Try_Seconds;
         Staged.Has_Update := True;
      end if;
      if Local.Set_List then
         Staged.Set_List := True;
         if Local.List_Len > 0 then
            Staged.List_Text (1 .. Local.List_Len) := Local.List_Text (1 .. Local.List_Len);
         end if;
         Staged.List_Len := Local.List_Len;
         Staged.List_Current := Local.List_Current;
         Staged.Has_Update := True;
      end if;
      if Local.Set_Detail then
         Staged.Set_Detail := True;
         if Local.Detail_Title_Len > 0 then
            Staged.Detail_Title (1 .. Local.Detail_Title_Len) :=
              Local.Detail_Title (1 .. Local.Detail_Title_Len);
         end if;
         Staged.Detail_Title_Len := Local.Detail_Title_Len;
         if Local.Detail_Text_Len > 0 then
            Staged.Detail_Text (1 .. Local.Detail_Text_Len) :=
              Local.Detail_Text (1 .. Local.Detail_Text_Len);
         end if;
         Staged.Detail_Text_Len := Local.Detail_Text_Len;
         Staged.Has_Update := True;
      end if;
      if Local.Set_Feedback then
         Staged.Set_Feedback := True;
         Staged.Feedback := Local.Feedback;
         Staged.Has_Update := True;
      end if;
      if Local.Set_Builder_Status then
         Staged.Set_Builder_Status := True;
         Staged.Builder_Status := Local.Builder_Status;
         Staged.Has_Update := True;
      end if;
   end Merge_Staged_Locked;

   procedure Run_Load_Diff
     (Sel, Cur, Count : Natural;
      Local           : in out Staged_Result)
   is
      Len : Natural := 0;
      OK  : Boolean := False;
   begin
      if not SC.Has_Observer or else Count = 0 then
         Set_Staged_Detail (Local, "Snapshot details", "");
         return;
      end if;
      if Sel = Cur then
         SC.Show (Unsigned_64 (Sel), Text_Buf, Len, OK);
         if OK and then Len > 0 then
            Set_Staged_Detail
              (Local, "Active snapshot #" & Img (Sel) & " (record)", Text_Buf (1 .. Len));
         else
            Set_Staged_Detail
              (Local, "Active snapshot #" & Img (Sel), "Currently running snapshot.");
         end if;
      else
         SC.Diff (Unsigned_64 (Cur), Unsigned_64 (Sel), Text_Buf, Len, OK);
         if OK and then Len > 0 then
            Set_Staged_Detail
              (Local, "Diff #" & Img (Cur) & " -> #" & Img (Sel), Text_Buf (1 .. Len));
         else
            Set_Staged_Detail
              (Local, "Diff #" & Img (Cur) & " -> #" & Img (Sel), "No differences.");
         end if;
      end if;
   end Run_Load_Diff;

   procedure Run_Refresh
     (Sel   : Natural;
      Local : in out Staged_Result)
   is
      Cur, Lat, Try_Rem : Unsigned_64 := 0;
      Try_On            : Boolean := False;
      OK                : Boolean := False;
      Len               : Natural := 0;
      List_Cur          : Unsigned_64 := 0;
      Cur_Nat           : Natural := 0;
      Eff_Sel           : Natural := Sel;
   begin
      if not SC.Has_Observer then
         Local.Set_Try := True;
         Local.Try_Active := False;
         Local.Try_Seconds := 0;
         Local.Set_List := True;
         Local.List_Len := 0;
         Local.List_Current := 0;
         Set_Staged_Detail
           (Local, "System Snapshots", "snapshots.svc is not running on this boot profile.");
         return;
      end if;
      SC.Status (Cur, Lat, Try_On, Try_Rem, OK);
      if OK then
         Local.Set_Try := True;
         Local.Try_Active := Try_On;
         Local.Try_Seconds :=
           (if Try_Rem > Unsigned_64 (Natural'Last) then Natural'Last else Natural (Try_Rem));
      end if;
      SC.List (Text_Buf, Len, List_Cur, OK);
      if OK then
         Cur_Nat :=
           (if List_Cur > Unsigned_64 (Natural'Last) then Natural'Last else Natural (List_Cur));
         Local.Set_List := True;
         if Len > 0 then
            Local.List_Text (1 .. Len) := Text_Buf (1 .. Len);
         end if;
         Local.List_Len := Len;
         Local.List_Current := Cur_Nat;
         if Eff_Sel = 0 then
            Eff_Sel := Cur_Nat;
         end if;
         Run_Load_Diff (Eff_Sel, Cur_Nat, (if Len > 0 then 1 else 0), Local);
      else
         Local.Set_Feedback := True;
         Local.Feedback := DS.Line_Of ("Could not read snapshots from snapshots.svc");
      end if;
   end Run_Refresh;

   procedure Run_Builder_Refresh
     (Secrets_EP : CuBit.Handles.Endpoint;
      Local      : in out Staged_Result)
   is
      Buf     : CuBit.Memory_Loans.Buffer;
      Lent    : Boolean := False;
      Reply_W : CuBit.Messages.MessageWords;
      Outcome : Sec.Call_Outcome;
   begin
      Local.Set_Builder_Status := True;
      if not CuBit.Handles.Valid (Secrets_EP) then
         Local.Builder_Status :=
           DS.Line_Of ("secrets.svc unavailable on this profile", Available => False);
         return;
      end if;
      CuBit.Memory_Loans.Create_Mapped (1, Buf, Lent);
      if not Lent then
         Local.Builder_Status :=
           DS.Line_Of ("Could not allocate IPC buffer for secrets.svc", Available => False);
         return;
      end if;
      Sec.Call_Contract
        (Target      => Secrets_EP,
         Op          => CS.Op_Get_Builder_Certs,
         Words       => [0, 0, 0, 0],
         Word_Count  => 4,
         Loan        => Buf,
         Reply_Words => Reply_W,
         Outcome     => Outcome,
         Deadline_Ms => 2_000,
         Wipe_After  => False);
      CuBit.Memory_Loans.Close (Buf);
      if Outcome.Kind = Sec.Done then
         Local.Builder_Status :=
           DS.Line_Of ("Active local builder key: " & Suite_Label (Reply_W (2)) &
                       " (" & Digest_Label (Reply_W (3)) & ", sealed in secrets.svc)",
                       Available => True);
      elsif Outcome.Kind = Sec.Protocol_Refused
        and then SP."=" (Outcome.Refusal, SP.Not_Stored)
      then
         Local.Builder_Status :=
           DS.Line_Of ("No local builder key yet (click Init Local Builder Key to create)",
                       Available => False);
      elsif Outcome.Kind = Sec.Protocol_Refused
        and then SP."=" (Outcome.Refusal, SP.Vault_Locked)
      then
         Local.Builder_Status :=
           DS.Line_Of ("Vault locked: unlock secrets.svc before signing", Available => False);
      else
         Local.Builder_Status :=
           DS.Line_Of ("Local builder key status unavailable", Available => False);
      end if;
   end Run_Builder_Refresh;

   procedure Run_Builder_Init
     (Secrets_EP : CuBit.Handles.Endpoint;
      Local      : in out Staged_Result)
   is
      Buf     : CuBit.Memory_Loans.Buffer;
      Lent    : Boolean := False;
      Reply_W : CuBit.Messages.MessageWords;
      Outcome : Sec.Call_Outcome;
      Name    : constant String := "local-builder";
   begin
      Local.Set_Builder_Status := True;
      if not CuBit.Handles.Valid (Secrets_EP) then
         Local.Builder_Status :=
           DS.Line_Of ("secrets.svc unavailable on this profile", Available => False);
         return;
      end if;
      CuBit.Memory_Loans.Create_Mapped (1, Buf, Lent);
      if not Lent then
         Local.Builder_Status :=
           DS.Line_Of ("Could not allocate IPC buffer for secrets.svc", Available => False);
         return;
      end if;
      declare
         Loan_Page : String (1 .. SP.Builder_Page_Bytes) with Import, Address => Buf.Base;
      begin
         Loan_Page (1 .. Name'Length) := Name;
      end;
      Sec.Call_Contract
        (Target      => Secrets_EP,
         Op          => CS.Op_Init_Builder_Key,
         Words       => [Unsigned_64 (SP.Signature_Suite'Enum_Rep (SP.Suite_Default)),
                         0, Unsigned_64 (Name'Length), 0],
         Word_Count  => 4,
         Loan        => Buf,
         Reply_Words => Reply_W,
         Outcome     => Outcome,
         Deadline_Ms => 5_000,
         Wipe_After  => False);
      CuBit.Memory_Loans.Close (Buf);
      if Outcome.Kind = Sec.Done then
         Local.Builder_Status :=
           DS.Line_Of ("Initialized local builder key: " & Suite_Label (Reply_W (2)) &
                       " (" & Digest_Label (Reply_W (3)) & ", sealed in secrets.svc)",
                       Available => True);
      else
         Local.Builder_Status :=
           DS.Line_Of ("Builder key init failed (code" & Img64 (Reply_W (0)) & ")",
                       Available => False);
      end if;
   end Run_Builder_Init;

   procedure Run_Action
     (Action : DS.Snapshot_Action;
      Sel    : Natural;
      Cur_In : Natural;
      Count  : Natural;
      Local  : in out Staged_Result)
   is
      New_N, Outc, Det, Cur, Removed, Kept : Unsigned_64 := 0;
      pragma Warnings (Off, Outc);
      pragma Warnings (Off, Det);
      Msg_Len       : Natural := 0;
      Starred, OK   : Boolean := False;
   begin
      case Action is
         when DS.Snap_No_Action =>
            return;
         when DS.Snap_Action_Refresh =>
            Run_Refresh (Sel, Local);
         when DS.Snap_Action_Select =>
            Run_Load_Diff (Sel, Cur_In, Count, Local);
         when DS.Snap_Action_Record =>
            Local.Set_Feedback := True;
            if not SC.Has_Control then
               Local.Feedback := DS.Line_Of ("Snapshots control role not granted");
            else
               SC.Record_Snapshot ("desktop-recorded", New_N, OK);
               if OK then
                  Local.Feedback := DS.Line_Of ("Recorded snapshot #" & Img64 (New_N));
                  Run_Refresh (Sel, Local);
               else
                  Local.Feedback := DS.Line_Of ("Failed to record snapshot");
               end if;
            end if;
         when DS.Snap_Action_Rollback =>
            Local.Set_Feedback := True;
            if not SC.Has_Control then
               Local.Feedback := DS.Line_Of ("Snapshots control role not granted");
            else
               SC.Rollback (0, Outc, Det, Cur, Text_Buf, Msg_Len, OK);
               if OK then
                  Local.Feedback := DS.Line_Of ("Rolled back to snapshot #" & Img64 (Cur));
                  Run_Refresh (Sel, Local);
               else
                  Local.Feedback := DS.Line_Of
                    (if Msg_Len > 0 then Text_Buf (1 .. Msg_Len)
                     else "Rollback refused (no previous snapshot)");
               end if;
            end if;
         when DS.Snap_Action_Try =>
            Local.Set_Feedback := True;
            if not SC.Has_Control then
               Local.Feedback := DS.Line_Of ("Snapshots control role not granted");
            else
               SC.Switch_To (Unsigned_64 (Sel), 60, Outc, Det, Cur, Text_Buf, Msg_Len, OK);
               if OK then
                  Local.Feedback := DS.Line_Of ("Trying snapshot #" & Img (Sel) & " (60s auto-revert)");
                  Run_Refresh (Sel, Local);
               else
                  Local.Feedback := DS.Line_Of
                    (if Msg_Len > 0 then Text_Buf (1 .. Msg_Len) else "Try-It switch refused");
               end if;
            end if;
         when DS.Snap_Action_Switch =>
            Local.Set_Feedback := True;
            if not SC.Has_Control then
               Local.Feedback := DS.Line_Of ("Snapshots control role not granted");
            else
               SC.Switch_To (Unsigned_64 (Sel), 0, Outc, Det, Cur, Text_Buf, Msg_Len, OK);
               if OK then
                  Local.Feedback := DS.Line_Of ("Switched to snapshot #" & Img64 (Cur));
                  Run_Refresh (Sel, Local);
               else
                  Local.Feedback := DS.Line_Of
                    (if Msg_Len > 0 then Text_Buf (1 .. Msg_Len) else "Switch refused");
               end if;
            end if;
         when DS.Snap_Action_Keep =>
            Local.Set_Feedback := True;
            if SC.Has_Control then
               SC.Confirm_Try (Cur, OK);
               if OK then
                  Local.Feedback := DS.Line_Of ("Kept snapshot #" & Img64 (Cur) & " permanently");
                  Run_Refresh (Sel, Local);
               else
                  Local.Feedback := DS.Line_Of ("Could not confirm Try-It");
               end if;
            end if;
         when DS.Snap_Action_Revert_Try =>
            Local.Set_Feedback := True;
            if SC.Has_Control then
               SC.Rollback (0, Outc, Det, Cur, Text_Buf, Msg_Len, OK);
               if OK then
                  Local.Feedback := DS.Line_Of ("Reverted to snapshot #" & Img64 (Cur));
                  Run_Refresh (Sel, Local);
               else
                  Local.Feedback := DS.Line_Of ("Revert failed");
               end if;
            end if;
         when DS.Snap_Action_Star =>
            Local.Set_Feedback := True;
            if SC.Has_Control then
               SC.Toggle_Star (Unsigned_64 (Sel), Starred, OK);
               if OK then
                  Local.Feedback := DS.Line_Of
                    ("Snapshot #" & Img (Sel) &
                     (if Starred then " starred (protected from GC)" else " unstarred"));
                  Run_Refresh (Sel, Local);
               else
                  Local.Feedback := DS.Line_Of ("Failed to toggle star");
               end if;
            end if;
         when DS.Snap_Action_Export =>
            Local.Set_Feedback := True;
            if SC.Has_Observer then
               SC.Export_Declarative (Unsigned_64 (Sel), Text_Buf, Msg_Len, OK);
               if OK and then Msg_Len > 0 then
                  Set_Staged_Detail
                    (Local, "Exported CCL #" & Img (Sel) & " (secret-free)", Text_Buf (1 .. Msg_Len));
                  Local.Feedback := DS.Line_Of
                    ("Exported declarative CCL for #" & Img (Sel) & " (0 secrets)");
               else
                  Local.Feedback := DS.Line_Of ("Export failed");
               end if;
            end if;
         when DS.Snap_Action_GC =>
            Local.Set_Feedback := True;
            if SC.Has_Control then
               SC.GC_Storehouse (5, Removed, Kept, OK);
               if OK then
                  Local.Feedback := DS.Line_Of
                    ("Storehouse GC: removed " & Img64 (Removed) & ", kept " & Img64 (Kept));
               else
                  Local.Feedback := DS.Line_Of ("Storehouse GC failed");
               end if;
            end if;
      end case;
   end Run_Action;

   procedure Step_Snapshots
     (More_Work   : out Boolean;
      Notify_Main : out Boolean)
   is
      Do_Action   : DS.Snapshot_Action := DS.Snap_No_Action;
      A_Sel       : Natural := 0;
      A_Cur       : Natural := 0;
      A_Count     : Natural := 0;
      Do_Refresh  : Boolean := False;
      R_Sel       : Natural := 0;
      Do_B_Ref    : Boolean := False;
      Do_B_Init   : Boolean := False;
      Do_Tick     : Boolean := False;
      Prev_On     : Boolean := False;
      Sec_EP      : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
      Local       : Staged_Result;
      Did_Work    : Boolean := False;
      Produced    : Boolean := False;
   begin
      More_Work := False;
      Notify_Main := False;

      AW.Lock;
      if Stopped then
         AW.Set_Pending_Locked (AW.Job_Snapshots_Cmd, False);
         AW.Unlock;
         return;
      end if;

      Sec_EP := Secrets_Endpoint;
      if Pending_Action /= DS.Snap_No_Action then
         Do_Action := Pending_Action;
         A_Sel := Action_Sel;
         A_Cur := Action_Cur;
         A_Count := Action_Count;
         Pending_Action := DS.Snap_No_Action;
         Did_Work := True;
      elsif Want_Builder_Init then
         Do_B_Init := True;
         Want_Builder_Init := False;
         Did_Work := True;
      elsif Want_Refresh then
         Do_Refresh := True;
         R_Sel := Want_Sel;
         Want_Refresh := False;
         Did_Work := True;
      elsif Want_Builder_Refresh then
         Do_B_Ref := True;
         Want_Builder_Refresh := False;
         Did_Work := True;
      elsif Want_Tick then
         Do_Tick := True;
         Prev_On := Tick_Prev_On;
         Want_Tick := False;
         Did_Work := True;
      end if;
      AW.Set_Pending_Locked (AW.Job_Snapshots_Cmd, Has_Pending_Locked);
      AW.Unlock;

      if not Did_Work then
         return;
      end if;

      begin
         if Do_Action /= DS.Snap_No_Action then
            Run_Action (Do_Action, A_Sel, A_Cur, A_Count, Local);
         elsif Do_B_Init then
            Run_Builder_Init (Sec_EP, Local);
         elsif Do_Refresh then
            Run_Refresh (R_Sel, Local);
         elsif Do_B_Ref then
            Run_Builder_Refresh (Sec_EP, Local);
         elsif Do_Tick and then SC.Has_Observer then
            declare
               Cur, Lat, Try_Rem : Unsigned_64 := 0;
               Try_On, OK        : Boolean := False;
            begin
               SC.Status (Cur, Lat, Try_On, Try_Rem, OK);
               if OK then
                  Local.Set_Try := True;
                  Local.Try_Active := Try_On;
                  Local.Try_Seconds :=
                    (if Try_Rem > Unsigned_64 (Natural'Last) then Natural'Last
                     else Natural (Try_Rem));
                  if Prev_On and then not Try_On then
                     Local.Set_Feedback := True;
                     Local.Feedback := DS.Line_Of ("Try-It expired: reverted automatically");
                     Run_Refresh (0, Local);
                  end if;
               end if;
            end;
         end if;
      exception
         when E : others =>
            begin
               CuBit.Messages.debugPrint
                 ("desktop: snapshots worker exception: " &
                  Ada.Exceptions.Exception_Information (E) & ASCII.LF);
            exception
               when others =>
                  null;
            end;
      end;

      Produced := Local.Set_Try or else Local.Set_List or else Local.Set_Detail
        or else Local.Set_Feedback or else Local.Set_Builder_Status;

      AW.Lock;
      if not Stopped then
         Merge_Staged_Locked (Local);
         AW.Set_Ready_Locked (AW.Job_Snapshots_Cmd, Staged.Has_Update);
         More_Work := Has_Pending_Locked;
         AW.Set_Pending_Locked (AW.Job_Snapshots_Cmd, More_Work);
         Notify_Main := Produced and then Staged.Has_Update;
      else
         AW.Set_Pending_Locked (AW.Job_Snapshots_Cmd, False);
      end if;
      AW.Unlock;
   end Step_Snapshots;

   procedure Ensure_Registered_Locked is
   begin
      if not Handler_Registered then
         AW.Register_Handler_Locked (AW.Job_Snapshots_Cmd, Step_Snapshots'Access);
         Handler_Registered := True;
      end if;
   end Ensure_Registered_Locked;

   procedure Ensure_Registered is
   begin
      AW.Lock;
      Ensure_Registered_Locked;
      AW.Unlock;
      AW.Start;
   end Ensure_Registered;

   procedure Initialize
     (Observer : CuBit.Handles.Startup.Optional_Endpoint;
      Control  : CuBit.Handles.Startup.Optional_Endpoint;
      Secrets  : CuBit.Handles.Startup.Optional_Endpoint)
   is
      Obs : constant CuBit.Handles.Endpoint :=
        (if Observer.Present then Observer.Value else CuBit.Handles.No_Endpoint);
      Ctl : constant CuBit.Handles.Endpoint :=
        (if Control.Present then Control.Value else CuBit.Handles.No_Endpoint);
   begin
      SC.Bind (Obs, Ctl);
      AW.Lock;
      Secrets_Endpoint :=
        (if Secrets.Present then Secrets.Value else CuBit.Handles.No_Endpoint);
      Stopped := False;
      Ensure_Registered_Locked;
      AW.Unlock;
      AW.Start;
   end Initialize;

   procedure Apply_Staged (View : in out DS.State; Local : Staged_Result; Changed : out Boolean) is
   begin
      Changed := False;
      if not Local.Has_Update then
         return;
      end if;
      if Local.Set_Try then
         if View.Snap_Try_Active /= Local.Try_Active
           or else View.Snap_Try_Seconds /= Local.Try_Seconds
         then
            Changed := True;
         end if;
         View.Snap_Try_Active := Local.Try_Active;
         View.Snap_Try_Seconds := Local.Try_Seconds;
      end if;
      if Local.Set_List then
         DS.Set_Snapshots_List (View, Local.List_Text (1 .. Local.List_Len), Local.List_Current);
         Changed := True;
      end if;
      if Local.Set_Detail then
         DS.Set_Snapshot_Detail
           (View,
            Local.Detail_Title (1 .. Local.Detail_Title_Len),
            Local.Detail_Text (1 .. Local.Detail_Text_Len));
         Changed := True;
      end if;
      if Local.Set_Feedback then
         View.Snap_Feedback := Local.Feedback;
         Changed := True;
      end if;
      if Local.Set_Builder_Status then
         View.Builder_Key_Status := Local.Builder_Status;
         Changed := True;
      end if;
   end Apply_Staged;

   function Has_Ready return Boolean is
      Result : Boolean;
   begin
      AW.Lock;
      Result := Staged.Has_Update;
      AW.Unlock;
      return Result;
   end Has_Ready;

   procedure Apply_Ready
     (View    : in out DS.State;
      Changed : out Boolean)
   is
      Local : Staged_Result;
   begin
      AW.Lock;
      Local := Staged;
      Staged := (others => <>);
      AW.Set_Ready_Locked (AW.Job_Snapshots_Cmd, False);
      AW.Unlock;
      Apply_Staged (View, Local, Changed);
   end Apply_Ready;

   procedure Refresh (View : in out DS.State) is
      Ign : Boolean;
      pragma Warnings (Off, Ign);
   begin
      Apply_Ready (View, Ign);
      View.Snap_Available := SC.Has_Observer;
      View.Snap_Control_Available := SC.Has_Control;
      if not SC.Has_Observer then
         View.Snap_Count := 0;
         View.Snap_Selected := 0;
         View.Snap_Try_Active := False;
         View.Snap_Try_Seconds := 0;
         DS.Set_Snapshot_Detail (View, "System Snapshots",
                                 "snapshots.svc is not running on this boot profile.");
         return;
      end if;
      Ensure_Registered;
      AW.Lock;
      if not Stopped then
         Want_Refresh := True;
         Want_Sel := DS.Selected_Snapshot_Number (View);
         AW.Set_Pending_Locked (AW.Job_Snapshots_Cmd, True);
      end if;
      AW.Unlock;
      AW.Signal_Work;
   end Refresh;

   function Format_Key_ID (KID : Unsigned_64) return String is
      Hex : constant String (1 .. 16) := "0123456789abcdef";
      H16 : String (1 .. 16);
      X   : Unsigned_64 := KID;
   begin
      for I in reverse 1 .. 16 loop
         H16 (I) := Hex (Natural (X and 16#F#) + 1);
         X := Shift_Right (X, 4);
      end loop;
      return "0x" & H16 (1 .. 4) & "-" & H16 (5 .. 8) & "-" & H16 (9 .. 12) & "-" & H16 (13 .. 16);
   end Format_Key_ID;

   procedure Refresh_System_Trust_Chain (View : in out DS.State) is
      package TCV renames CuBit.UI.Trust_Chain_View;
      Ver        : constant Unsigned_64 := CuBit.System_Facts.Kernel_Version_Packed;
      Abi        : constant Unsigned_64 := CuBit.System_Facts.Kernel_ABI_Packed;
      Gen        : constant Unsigned_64 := CuBit.System_Facts.Kernel_Swap_Generation;
      Sec        : constant Unsigned_64 := CuBit.System_Facts.Kernel_Boot_Security_Flags;
      KID        : constant Unsigned_64 := CuBit.System_Facts.Kernel_Trust_Anchor_Key_ID;
      Maj        : constant Unsigned_64 := Shift_Right (Ver, 32) and 16#FFFF#;
      Min        : constant Unsigned_64 := Shift_Right (Ver, 16) and 16#FFFF#;
      Pat        : constant Unsigned_64 := Ver and 16#FFFF#;
      AMaj       : constant Unsigned_64 := Shift_Right (Abi, 16) and 16#FFFF#;
      AMin       : constant Unsigned_64 := Abi and 16#FFFF#;
      SB_On      : constant Boolean := (Sec and 16#01#) /= 0;
      Has_Anchor : constant Boolean := (Sec and 16#02#) /= 0;
      Embedded   : constant Boolean := (Sec and 16#04#) /= 0;
      Man_Signed : constant Boolean := (Sec and 16#08#) /= 0;
      Locked     : constant Boolean := (Sec and 16#10#) /= 0;
      Top_St     : constant TCV.Card_Status :=
        (if SB_On and then Has_Anchor and then Embedded and then Man_Signed
         then TCV.Trusted
         else TCV.Dev_Build);
   begin
      View.Trust_Chain := (others => <>);
      TCV.Set_Card
        (View.Trust_Chain, 1,
         Subject     => "CuBitOS Kernel " & Img64 (Maj) & "." & Img64 (Min) & "."
                        & Img64 (Pat) & " (live swap #" & Img64 (Gen) & ")",
         Relation    => "",
         Summary     => "Currently running in memory",
         Technical   => "com.cubit-os.kernel | ABI " & Img64 (AMaj) & "." & Img64 (AMin),
         Status      => Top_St);

      if Has_Anchor then
         TCV.Set_Card
           (View.Trust_Chain, 2,
            Subject     => "CuBitOS Official Release Key",
            Relation    => "Signed by",
            Summary     => (if Embedded
                            then "Built into your CuBitOS startup software (cannot be changed by apps)"
                            else "Loaded from development startup disk"),
            Fingerprint => "Key ID: " & Format_Key_ID (KID),
            Technical   => (if Locked then "Pinned read-only in kernel memory"
                            else "Unlocked development anchor"),
            Status      => (if Embedded and then Locked then TCV.Trusted else TCV.Dev_Build));
      else
         TCV.Set_Card
           (View.Trust_Chain, 2,
            Subject     => "No Signing Key Found",
            Relation    => "Signed by",
            Summary     => (if Locked then "Live kernel upgrades are blocked without a verified key"
                            else "Running in local developer mode"),
            Technical   => "Kernel_Trust_Anchor_Key_ID = 0",
            Status      => (if Locked then TCV.Blocked else TCV.Dev_Build));
      end if;

      TCV.Set_Card
        (View.Trust_Chain, 3,
         Subject     => (if SB_On then "Your Computer's Secure Boot" else "Secure Boot is Turned Off"),
         Relation    => "Protected by",
         Summary     => (if SB_On and then Man_Signed
                         then "Active on this computer - untrusted startup software is blocked"
                         else "Development mode - startup files are not checked by Secure Boot"),
         Technical   => (if SB_On then "UEFI SecureBoot=on (User Mode) + signed BOOT.CCL"
                         else "UEFI SecureBoot=off"),
         Status      => (if SB_On and then Man_Signed then TCV.Trusted else TCV.Dev_Build));
   end Refresh_System_Trust_Chain;

   procedure Refresh_Builder_Key (View : in out DS.State) is
      Ign : Boolean;
      pragma Warnings (Off, Ign);
   begin
      Apply_Ready (View, Ign);
      Refresh_System_Trust_Chain (View);
      if not CuBit.Handles.Valid (Secrets_Endpoint) then
         View.Builder_Key_Status :=
           DS.Line_Of ("secrets.svc unavailable on this profile", Available => False);
         return;
      end if;
      Ensure_Registered;
      AW.Lock;
      if not Stopped then
         Want_Builder_Refresh := True;
         AW.Set_Pending_Locked (AW.Job_Snapshots_Cmd, True);
      end if;
      AW.Unlock;
      AW.Signal_Work;
   end Refresh_Builder_Key;

   procedure Init_Builder_Key (View : in out DS.State) is
   begin
      if not CuBit.Handles.Valid (Secrets_Endpoint) then
         View.Builder_Key_Status :=
           DS.Line_Of ("secrets.svc unavailable on this profile", Available => False);
         return;
      end if;
      View.Builder_Key_Status :=
        DS.Line_Of ("Initializing local builder key...", Available => False);
      Ensure_Registered;
      AW.Lock;
      if not Stopped then
         Want_Builder_Init := True;
         AW.Set_Pending_Locked (AW.Job_Snapshots_Cmd, True);
      end if;
      AW.Unlock;
      AW.Signal_Work;
   end Init_Builder_Key;

   procedure Enroll_Scoped_Signer
     (Prefix   : String;
      CA_DER   : String;
      Enrolled : out Boolean;
      Status   : out Desktop_Settings.Monitor_Line)
   is
      Buf     : CuBit.Memory_Loans.Buffer;
      Lent    : Boolean := False;
      Reply_W : CuBit.Messages.MessageWords;
      Outcome : Sec.Call_Outcome;
   begin
      Enrolled := False;
      if not CuBit.Handles.Valid (Secrets_Endpoint) then
         Status := DS.Line_Of ("secrets.svc unavailable on this profile");
         return;
      end if;
      if Prefix'Length = 0 or else CA_DER'Length = 0
        or else Prefix'Length + CA_DER'Length > SP.Builder_Page_Bytes
      then
         Status := DS.Line_Of ("Invalid signer prefix or certificate length");
         return;
      end if;
      CuBit.Memory_Loans.Create_Mapped (1, Buf, Lent);
      if not Lent then
         Status := DS.Line_Of ("Could not allocate IPC buffer for secrets.svc");
         return;
      end if;
      declare
         Loan_Page : String (1 .. SP.Builder_Page_Bytes) with Import, Address => Buf.Base;
      begin
         Loan_Page (1 .. Prefix'Length) := Prefix;
         Loan_Page (Prefix'Length + 1 .. Prefix'Length + CA_DER'Length) := CA_DER;
      end;
      Sec.Call_Contract
        (Target      => Secrets_Endpoint,
         Op          => CS.Op_Enroll_Scoped_Signer,
         Words       => [Unsigned_64 (Prefix'Length), Unsigned_64 (CA_DER'Length), 0, 0],
         Word_Count  => 4,
         Loan        => Buf,
         Reply_Words => Reply_W,
         Outcome     => Outcome,
         Deadline_Ms => 5_000,
         Wipe_After  => False);
      CuBit.Memory_Loans.Close (Buf);
      if Outcome.Kind = Sec.Done then
         Enrolled := True;
         Status := DS.Line_Of ("Enrolled scoped app signer for " & Prefix &
                               " (" & Img64 (Reply_W (0)) & " trusted anchor(s))",
                               Available => True);
      else
         Status := DS.Line_Of ("Scoped signer enrollment refused (code" & Img64 (Reply_W (0)) & ")");
      end if;
   end Enroll_Scoped_Signer;

   procedure Handle_Action
     (View    : in out DS.State;
      Changed : out Boolean)
   is
      Action : constant DS.Snapshot_Action := View.Pending_Snap_Action;
   begin
      View.Pending_Snap_Action := DS.Snap_No_Action;
      Apply_Ready (View, Changed);
      if Action = DS.Snap_No_Action then
         return;
      end if;
      Ensure_Registered;
      AW.Lock;
      if not Stopped then
         Pending_Action := Action;
         Action_Sel := DS.Selected_Snapshot_Number (View);
         Action_Cur := View.Snap_Current;
         Action_Count := View.Snap_Count;
         AW.Set_Pending_Locked (AW.Job_Snapshots_Cmd, True);
      end if;
      AW.Unlock;
      AW.Signal_Work;
   end Handle_Action;

   procedure Tick_Try_Countdown
     (View    : in out DS.State;
      Now_Ms  : Unsigned_64;
      Changed : out Boolean)
   is
   begin
      Apply_Ready (View, Changed);
      if not View.Snap_Try_Active or else not SC.Has_Observer then
         return;
      end if;
      if Last_Tick_Ms /= 0 and then Now_Ms >= Last_Tick_Ms
        and then Now_Ms - Last_Tick_Ms < 1_000
      then
         return;
      end if;
      Last_Tick_Ms := Now_Ms;
      Ensure_Registered;
      AW.Lock;
      if not Stopped then
         Want_Tick := True;
         Tick_Prev_On := View.Snap_Try_Active;
         AW.Set_Pending_Locked (AW.Job_Snapshots_Cmd, True);
      end if;
      AW.Unlock;
      AW.Signal_Work;
   end Tick_Try_Countdown;

   procedure Stop is
   begin
      AW.Lock;
      Stopped := True;
      Want_Refresh := False;
      Want_Builder_Refresh := False;
      Want_Builder_Init := False;
      Want_Tick := False;
      Pending_Action := DS.Snap_No_Action;
      Staged := (others => <>);
      AW.Set_Pending_Locked (AW.Job_Snapshots_Cmd, False);
      AW.Set_Ready_Locked (AW.Job_Snapshots_Cmd, False);
      AW.Unlock;
   end Stop;

end Desktop_Snapshots;
