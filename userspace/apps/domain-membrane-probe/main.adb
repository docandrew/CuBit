------------------------------------------------------------------------------
--  CuBit Trust Domain membrane probe (CTX-001)
--
--  Runs in procmgr's place (headless --test domain-membrane) so it holds
--  Process_Root, Domain_Authority, Filesystem, and Test_Console_Object.
--  Spawns live domain-membrane-worker processes into distinct Trust Domains
--  (Work, Work_Child, Web, Broker) and tests every Slice 2 kernel guarantee:
--    1. Domain forest creation, Inspect, Shield_Downgrade, Already_Started
--    2. senderDomain stamping on memory IPC & register-only r12 fastpath
--    3. Local_Only & mismatched-Bridge CAP_ENDPOINT membrane enforcement
--    4. Broker CAP_MEMORY lending + RIGHT_GRANT strip + Move-with-Grant refusal
--    5. Compromised-Broker anti-smuggling (Copy and Move refused)
--    6. Freeze/Unfreeze subtree semantics (Domain_Frozen, Parent_Not_Active)
--    7. O(1) Revoke subtree + End_For_Domain_Teardown overriding broker adoption
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with System.Storage_Elements; use System.Storage_Elements;

with Capability_ABI;
with Domain_ABI;
with Domain_Identities;
with CuBit.Filesystems;
with CuBit.Handles; use CuBit.Handles;
with CuBit.Handles.Boot_Roots;
with CuBit.Handles.Control;
with CuBit.Handles.Domains;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Handles.Test_Consoles;
with CuBit.Launch_Envelopes;
with CuBit.Memory_Loans;
with CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Process_IDs;
with CuBit.Startup_Tables;
with CuBit.Waits;

procedure Main is
   package DA renames Domain_ABI;
   package DI renames Domain_Identities;
   package Dom renames CuBit.Handles.Domains;
   package HC renames CuBit.Handles.Control;
   package IPC renames CuBit.Handles.IPC;
   package LE renames CuBit.Launch_Envelopes;
   package MO renames CuBit.Handles.Memory_Objects;
   package M renames CuBit.Messages;
   package ST renames CuBit.Startup_Tables;
   use type Capability_ABI.Refusal;
   use type DA.Outcome;
   use type DI.Domain_Identity;
   use type Dom.Domain_State_Kind;
   use type Dom.Domain_Depth;
   use type Dom.Domain_Epoch_Number;
   use type M.Call_Ending;

   Roots : constant CuBit.Handles.Boot_Roots.Launcher_Handles :=
     CuBit.Handles.Boot_Roots.Process_Manager;
   Passed : Boolean := True;

   --  Worker command labels (must match domain-membrane-worker/main.adb).
   Cmd_Ping               : constant Unsigned_32 := 16#6001#;
   Cmd_Ping_Fast          : constant Unsigned_32 := 16#6002#;
   Cmd_Store_Endpoint     : constant Unsigned_32 := 16#6003#;
   Cmd_Create_Write_Mem   : constant Unsigned_32 := 16#6005#;
   Cmd_Send_Mem_Copy      : constant Unsigned_32 := 16#6006#;
   Cmd_Send_Mem_Move      : constant Unsigned_32 := 16#6007#;
   Cmd_Read_Mapped_Mem    : constant Unsigned_32 := 16#6009#;
   Cmd_Open_Channel       : constant Unsigned_32 := 16#600C#;

   Pong_Magic : constant Unsigned_64 := 16#504F_4E47#;
   Mem_Secret : constant Unsigned_64 := 16#CAFE_BABE_1234_5678#;

   Read_Write_Grant : constant Rights :=
     (Read | Write | Grant => True, others => False);

   procedure Say (Text : String) is
      Answer : CuBit.Handles.Test_Consoles.Outcome;
      pragma Unreferenced (Answer);
   begin
      Answer := CuBit.Handles.Test_Consoles.Write
        (Roots.Test_Console_Object, "domain-membrane: " & Text & ASCII.LF);
   end Say;

   procedure Check (Condition : Boolean; Name : String) is
   begin
      Say (Name & (if Condition then " PASS" else " FAIL"));
      Passed := Passed and then Condition;
   end Check;

   procedure Idle with No_Return is
      Ignore : Unsigned_64;
   begin
      loop
         Ignore := CuBit.Waits.Sleep_For (1000);
      end loop;
   end Idle;

   function Deadline_Ms (Delta_Ms : Unsigned_64) return Unsigned_64 is
     (CuBit.Monotonic.Milliseconds + Delta_Ms);

   ---------------------------------------------------------------------------
   --  Read /domain-membrane-worker.app from Roots.Filesystem into private BSS
   --  pages (SEC-025: SPAWN refuses ELF images in shared memory-object pages).
   ---------------------------------------------------------------------------
   Max_Image_Bytes : constant := 2 * 1024 * 1024;  --  2 MiB
   Image_Storage   : Storage_Array (1 .. Max_Image_Bytes) := [others => 0]
     with Alignment => 4096;
   Image_Base      : constant System.Address := Image_Storage'Address;
   Image_Size      : Unsigned_64 := 0;

   function Load_Worker_Image return Boolean is
      Path       : constant String := "/domain-membrane-worker.app";
      Path_Buf   : CuBit.Memory_Loans.Buffer;
      Win_Buf    : CuBit.Memory_Loans.Buffer;
      OK         : Boolean;
      Msg        : M.Message;
      Tag        : M.MessageTag;
      Handle     : CuBit.Filesystems.File_Handle := 0;
      File_Size  : Unsigned_64 := 0;
      Offset     : Unsigned_64 := 0;
      Chunk_Max  : constant Unsigned_64 := 256 * 4096;  --  1 MiB window
   begin
      CuBit.Memory_Loans.Create_Mapped (1, Path_Buf, OK);
      if not OK then
         return False;
      end if;
      CuBit.Memory_Loans.Create_Mapped (256, Win_Buf, OK);
      if not OK then
         return False;
      end if;

      declare
         Bytes : array (0 .. Path'Length - 1) of Unsigned_8
           with Import, Address => Path_Buf.Base;
      begin
         for I in 0 .. Path'Length - 1 loop
            Bytes (I) := Unsigned_8 (Character'Pos (Path (Path'First + I)));
         end loop;
      end;

      --  Wait briefly if filesystem.svc is still finishing initial mount.
      for Attempt in 1 .. 40 loop
         Msg := CuBit.Filesystems.Open_Request
           (CuBit.Filesystems.Nonempty_Path_Byte_Count (Path'Length));
         Tag := CuBit.Memory_Loans.Call_Lending
           (Roots.Filesystem, Msg, Path_Buf, Writable => False,
            Deadline => Deadline_Ms (5_000));
         if Tag.label = CuBit.Filesystems.REPLY_OK then
            Handle := CuBit.Filesystems.File_Handle (Msg.words (0));
            File_Size := Msg.words (1);
            exit;
         end if;
         declare
            Ignore : constant Unsigned_64 := CuBit.Waits.Sleep_For (100);
            pragma Unreferenced (Ignore);
         begin
            null;
         end;
      end loop;

      if File_Size = 0 or else File_Size > Unsigned_64 (Max_Image_Bytes) then
         return False;
      end if;

      while Offset < File_Size loop
         declare
            Remaining : constant Unsigned_64 := File_Size - Offset;
            Want      : constant Unsigned_64 :=
              (if Remaining > Chunk_Max then Chunk_Max else Remaining);
         begin
            Msg := CuBit.Filesystems.Read_Request (Handle, Want);
            Tag := CuBit.Memory_Loans.Call_Lending
              (Roots.Filesystem, Msg, Win_Buf, Writable => True,
               Deadline => Deadline_Ms (10_000));
            CuBit.Memory_Loans.Revoke_Peers (Win_Buf);
            if Tag.label /= CuBit.Filesystems.REPLY_OK or else Msg.words (0) /= Want then
               return False;
            end if;
            declare
               subtype Chunk_Bytes is Storage_Array (1 .. Storage_Offset (Want));
               Src : constant Chunk_Bytes with Import, Address => Win_Buf.Base;
               Dst : Chunk_Bytes with Import, Address => Image_Base + Storage_Offset (Offset);
            begin
               Dst := Src;
            end;
            Offset := Offset + Want;
         end;
      end loop;

      Msg := CuBit.Filesystems.Close_Request (Handle);
      Tag := IPC.Call (Roots.Filesystem, Msg, Deadline_Ms (5_000));
      Image_Size := File_Size;
      return Tag.label = CuBit.Filesystems.REPLY_OK;
   end Load_Worker_Image;

   ---------------------------------------------------------------------------
   --  Spawn a worker, bind it to Domain_Id, optionally bridge its mailbox to
   --  System_Domain, resume and deliver its minimal self-handles envelope.
   ---------------------------------------------------------------------------
   type Worker_Record is record
      OK      : Boolean := False;
      Child   : HC.Spawned_Child;
      Domain  : DI.Domain_Identity := DI.No_Domain;
   end record;

   procedure Spawn_Worker
     (Name         : String;
      Target_Dom   : DI.Domain_Identity;
      Start_Worker : Boolean;
      Bridge_Sys   : Boolean;
      W            : out Worker_Record;
      Broker_Sys   : Boolean := False)
   is
      SR       : HC.Spawn_Result;
      Outc     : DA.Outcome;
      T        : ST.Table := ST.Empty_Table;
      Raw_Tbl  : ST.Bytes (1 .. ST.Maximum_Table_Bytes) := [others => 0];
      Tbl_Len  : ST.Table_Length := 0;
      Env_Blk  : LE.Block (1 .. LE.Maximum_Overhead + 64) := [others => 0];
      Env_Len  : LE.Block_Length := 0;
      Fits     : Boolean := False;
      Env_Mem  : Unsigned_64 := Capability_ABI.No_Handle;
      Mem_OK   : Boolean := False;
      No_Words : HC.Bootstrap_Words (1 .. 0) := [];
   begin
      W := (OK => False, Child => <>, Domain => Target_Dom);
      SR := HC.Spawn (Roots.Process_Root, Image_Base, Image_Size, Name,
                      CuBit.Process_IDs.No_Process, (Kind => ST.Standard_Limit));
      if not SR.Spawned then
         return;
      end if;
      W.Child := SR.Value;

      if Target_Dom /= DI.System_Domain then
         Outc := Dom.Bind_Process (Roots.Domain_Authority, W.Child.Control, Target_Dom);
         if Outc /= DA.Done then
            return;
         end if;
      end if;

      if Broker_Sys then
         Outc := Dom.Mark_Broker (Roots.Domain_Authority, W.Child.Mailbox);
         if Outc /= DA.Done then
            return;
         end if;
      elsif Bridge_Sys then
         Outc := Dom.Create_Bridge (Roots.Domain_Authority, W.Child.Mailbox, DI.System_Domain);
         if Outc /= DA.Done then
            return;
         end if;
      end if;

      if not Start_Worker then
         W.OK := True;
         return;
      end if;

      --  Build minimal 3-entry startup table (self, self-process, self-recv).
      T.Count := 3;
      T.Entries (1) :=
        (Label       => ST.To_Name (ST.Self_Text),
         Kind        => ST.Endpoint,
         Requirement => ST.Required,
         State       => ST.Granted,
         Handle      => HC.Table_Word (W.Child.Child_Self));
      T.Entries (2) :=
        (Label       => ST.To_Name (ST.Self_Process_Text),
         Kind        => ST.Process,
         Requirement => ST.Required,
         State       => ST.Granted,
         Handle      => HC.Table_Word (W.Child.Child_Self_Process));
      T.Entries (3) :=
        (Label       => ST.To_Name (ST.Self_Recv_Text),
         Kind        => ST.Endpoint_Recv,
         Requirement => ST.Required,
         State       => ST.Granted,
         Handle      => HC.Table_Word (W.Child.Child_Self_Recv));

      ST.Encode (T, Raw_Tbl, Tbl_Len);
      LE.Append (Env_Blk, Env_Len, Raw_Tbl (1 .. Tbl_Len), Fits);
      if not Fits then
         return;
      end if;
      HC.Make_Envelope_Memory (Env_Blk'Address, Unsigned_64 (Env_Len), Env_Mem, Mem_OK);
      if not Mem_OK then
         return;
      end if;

      if not HC.Resume (W.Child.Child, W.Child.Control, 0, 0, Expect_Envelope => True) then
         HC.Close_Envelope_Memory (Env_Mem);
         return;
      end if;

      W.OK := HC.Deliver_Bootstrap
        (Target          => W.Child.Mailbox,
         Words           => No_Words,
         Count           => 0,
         Deadline_Ms     => Deadline_Ms (5_000),
         Envelope_Mem    => Env_Mem,
         Envelope_Bytes  => Unsigned_64 (Env_Len),
         Expect_Envelope => True);
      HC.Close_Envelope_Memory (Env_Mem);
   end Spawn_Worker;

   function Send_Cmd
     (Target : Endpoint;
      Label  : Unsigned_32;
      W0     : Unsigned_64 := 0;
      W1     : Unsigned_64 := 0;
      Rep    : out M.Message;
      Fast   : Boolean := False) return Boolean
   is
      Tag  : M.MessageTag;
      None : constant IPC.Sent_Handles (1 .. 0) := [];
      Res  : IPC.Call_Result;
   begin
      Rep := M.NULL_MESSAGE;
      Rep.tag.label := Label;
      Rep.tag.length := 2;
      Rep.words (0) := W0;
      Rep.words (1) := W1;
      if Fast then
         Tag := IPC.Call (Target, Rep, M.Wait_Forever);
         return M.Ending_Of (Tag) = M.Call_Answered;
      else
         Res := IPC.Call_With (Target, Rep, Deadline_Ms (2_000), None, 0);
         return Res.Answered and then M.Ending_Of (Res.Tag) = M.Call_Answered;
      end if;
   end Send_Cmd;

   function Give_Endpoint
     (Target   : Endpoint;
      Slot_Idx : Unsigned_64;
      Item     : Endpoint;
      Why      : out Capability_ABI.Refusal) return Boolean
   is
      Msg  : M.Message := M.NULL_MESSAGE;
      List : constant IPC.Sent_Handles (1 .. 1) :=
        [1 => IPC.Copied (Copy (Item, Read_Write_Grant))];
      Res  : IPC.Call_Result;
   begin
      Msg.tag.label := Cmd_Store_Endpoint;
      Msg.tag.length := 1;
      Msg.words (0) := Slot_Idx;
      Res := IPC.Call_With (Target, Msg, Deadline_Ms (2_000), List, 0);
      Why := Res.Received.Why;
      return Res.Answered
        and then M.Ending_Of (Res.Tag) = M.Call_Answered
        and then Msg.words (0) = 1;
   end Give_Endpoint;

   D_Work       : DI.Domain_Identity := DI.No_Domain;
   D_Work_Child : DI.Domain_Identity := DI.No_Domain;
   D_Web        : DI.Domain_Identity := DI.No_Domain;
   D_Broker     : DI.Domain_Identity := DI.No_Domain;

   W_Work       : Worker_Record;
   W_Work_Child : Worker_Record;
   W_Web        : Worker_Record;
   W_Broker     : Worker_Record;
   W_Local      : Worker_Record;

begin
   if not Roots.Valid then
      Idle;
   end if;
   HC.Use_Self_Process (Roots.Self_Process);
   MO.Use_Self_Process (Roots.Self_Process);
   IPC.Use_Own_Endpoint (Roots.Self_Recv);
   Say ("starting");

   --  1. Inspect System domain and create forest compartments.
   declare
      Sys_Info : constant Dom.Inspection :=
        Dom.Inspect (Roots.Domain_Authority, DI.No_Domain);
      CR_Work, CR_Downgrade, CR_Child, CR_Web, CR_Broker : Dom.Create_Result;
      Child_Info : Dom.Inspection;
   begin
      Check (Sys_Info.Outcome = DA.Done
             and then Sys_Info.Identity = DI.System_Domain
             and then Sys_Info.State = Dom.Active
             and then Sys_Info.Depth = 0
             and then not Sys_Info.Shielded,
             "inspect System domain");

      CR_Work := Dom.Create (Roots.Domain_Authority, DI.No_Domain, Shielded => True);
      CR_Web := Dom.Create (Roots.Domain_Authority, DI.No_Domain, Shielded => False);
      CR_Broker := Dom.Create (Roots.Domain_Authority, DI.No_Domain, Shielded => False);
      D_Work := CR_Work.Domain;
      D_Web := CR_Web.Domain;
      D_Broker := CR_Broker.Domain;
      Check (CR_Work.Outcome = DA.Done and then CR_Web.Outcome = DA.Done
             and then CR_Broker.Outcome = DA.Done
             and then D_Work /= DI.No_Domain and then D_Work /= D_Web
             and then D_Web /= D_Broker and then D_Work /= D_Broker,
             "create Work (Shielded), Web, Broker compartments");

      CR_Downgrade := Dom.Create (Roots.Domain_Authority, D_Work, Shielded => False);
      Check (CR_Downgrade.Outcome = DA.Shield_Downgrade,
             "non-shielded child under shielded parent refused");

      CR_Child := Dom.Create (Roots.Domain_Authority, D_Work, Shielded => True);
      D_Work_Child := CR_Child.Domain;
      Child_Info := Dom.Inspect (Roots.Domain_Authority, D_Work_Child);
      Check (CR_Child.Outcome = DA.Done
             and then Child_Info.Outcome = DA.Done
             and then Child_Info.Parent = D_Work
             and then Child_Info.Depth = 1
             and then Child_Info.Shielded,
             "create shielded Work_Child under Work");
   end;

   --  2. Load worker ELF and spawn live processes in all 4 domains.
   declare
      Loaded : constant Boolean := Load_Worker_Image;
   begin
      Check (Loaded, "load domain-membrane-worker ELF from filesystem");
      if not Loaded then
         Say ("done FAIL");
         Idle;
      end if;
   end;

   Spawn_Worker ("dm-work", D_Work, Start_Worker => True, Bridge_Sys => True, W => W_Work);
   Spawn_Worker ("dm-wchild", D_Work_Child, Start_Worker => True, Bridge_Sys => True, W => W_Work_Child);
   Spawn_Worker ("dm-web", D_Web, Start_Worker => True, Bridge_Sys => False, W => W_Web, Broker_Sys => True);
   Spawn_Worker ("dm-broker", D_Broker, Start_Worker => True, Bridge_Sys => False, W => W_Broker, Broker_Sys => True);
   Check (W_Work.OK and then W_Work_Child.OK and then W_Web.OK and then W_Broker.OK,
          "spawn, bind, and bootstrap workers across 4 domains");

   if not (W_Work.OK and then W_Work_Child.OK and then W_Web.OK and then W_Broker.OK) then
      Say ("done FAIL");
      Idle;
   end if;

   --  Bind_Process after Resume must be refused with Already_Started.
   Check (Dom.Bind_Process (Roots.Domain_Authority, W_Work.Child.Control, D_Web) =
            DA.Already_Started,
          "Bind_Process after start refused (Already_Started)");

   --  3. senderDomain stamping on memory IPC and register-only r12 fastpath.
   declare
      Rep_Mem, Rep_Fast_Work, Rep_Fast_Web, Rep_Fast_Broker : M.Message;
      OK1, OK2, OK3, OK4 : Boolean;
   begin
      OK1 := Send_Cmd (W_Work.Child.Mailbox, Cmd_Ping, Rep => Rep_Mem, Fast => False);
      OK2 := Send_Cmd (W_Work.Child.Mailbox, Cmd_Ping, Rep => Rep_Fast_Work, Fast => True);
      OK3 := Send_Cmd (W_Web.Child.Mailbox, Cmd_Ping, Rep => Rep_Fast_Web, Fast => True);
      OK4 := Send_Cmd (W_Broker.Child.Mailbox, Cmd_Ping, Rep => Rep_Fast_Broker, Fast => True);
      Check (OK1 and then Rep_Mem.words (0) = Pong_Magic
             and then Rep_Mem.senderDomain = D_Work
             and then DI.From_Word (Rep_Mem.words (1)) = DI.System_Domain,
             "senderDomain stamped on memory IPC");
      Check (OK2 and then OK3 and then OK4
             and then Rep_Fast_Work.senderDomain = D_Work
             and then Rep_Fast_Web.senderDomain = D_Web
             and then Rep_Fast_Broker.senderDomain = D_Broker
             and then DI.From_Word (Rep_Fast_Work.words (1)) = DI.System_Domain,
             "senderDomain stamped on register-only r12 fastpath");
   end;

   --  4. Local_Only & mismatched-Bridge CAP_ENDPOINT membrane checks.
   Spawn_Worker ("dm-local", D_Work, Start_Worker => False, Bridge_Sys => False, W => W_Local);
   Check (W_Local.OK, "spawn Local_Only target in Work");
   declare
      Msg  : M.Message := M.NULL_MESSAGE;
      None : constant IPC.Sent_Handles (1 .. 0) := [];
      Res  : IPC.Call_Result;
      Why1, Why2 : Capability_ABI.Refusal;
      G1, G2 : Boolean;
   begin
      Msg.tag.label := Cmd_Ping;
      Res := IPC.Call_With (W_Local.Child.Mailbox, Msg, Deadline_Ms (1_000), None, 0);
      Check (not Res.Answered and then Res.Received.Why = Capability_ABI.Cross_Domain_Refused,
             "direct cross-domain call to Local_Only refused (even from System)");

      G1 := Give_Endpoint (W_Web.Child.Mailbox, 2, W_Local.Child.Mailbox, Why1);
      Check (not G1 and then Why1 = Capability_ABI.Cross_Domain_Refused,
             "cross-domain transfer of Local_Only CAP_ENDPOINT refused");

      G2 := Give_Endpoint (W_Web.Child.Mailbox, 2, W_Work.Child.Mailbox, Why2);
      Check (not G2 and then Why2 = Capability_ABI.Cross_Domain_Refused,
             "transfer of System-bridged CAP_ENDPOINT into Web refused");
   end;

   --  5. Broker lending: Mark_Broker, register fastpath Work->Broker,
   --     Move-with-Grant refused, Copy lends CAP_MEMORY with GRANT stripped.
   declare
      Why_Work, Why_Web : Capability_ABI.Refusal;
      G_Work, G_Web : Boolean;
      Rep : M.Message;
      OK  : Boolean;
   begin
      Check (Dom.Mark_Broker (Roots.Domain_Authority, W_Broker.Child.Mailbox) = DA.Done,
             "mark Broker mailbox as Broker_Endpoint");
      G_Work := Give_Endpoint (W_Work.Child.Mailbox, 1, W_Broker.Child.Mailbox, Why_Work);
      G_Web := Give_Endpoint (W_Web.Child.Mailbox, 1, W_Broker.Child.Mailbox, Why_Web);
      pragma Unreferenced (Why_Work, Why_Web);
      Check (G_Work and then G_Web, "distribute Broker_Endpoint to Work and Web");

      OK := Send_Cmd (W_Work.Child.Mailbox, Cmd_Ping_Fast, 1, 16#AA#, Rep);
      Check (OK and then Rep.words (0) = 1
             and then Rep.words (1) = (16#AA# xor 16#FF#)
             and then DI.From_Word (Rep.words (2)) = D_Broker
             and then DI.From_Word (Rep.words (3)) = D_Work,
             "Work->Broker r12 fastpath stamps both domains accurately");

      OK := Send_Cmd (W_Work.Child.Mailbox, Cmd_Create_Write_Mem, Mem_Secret, 0, Rep);
      Check (OK and then Rep.words (0) = 1, "Work creates writable CAP_MEMORY with secret");

      OK := Send_Cmd (W_Work.Child.Mailbox, Cmd_Send_Mem_Move, 1, 0, Rep);
      Check (OK and then Rep.words (0) = 0
             and then Rep.words (1) = Capability_ABI.Refusal_Word (Capability_ABI.Cross_Domain_Refused),
             "cross-domain Move of CAP_MEMORY carrying GRANT refused");

      OK := Send_Cmd (W_Work.Child.Mailbox, Cmd_Send_Mem_Copy, 1, 0, Rep);
      Check (OK and then Rep.words (0) = 1
             and then Rep.words (1) = Mem_Secret
             and then Rep.words (2) = 0
             and then DI.From_Word (Rep.words (3)) = D_Work,
             "Work->Broker CAP_MEMORY Copy succeeds, Broker adopts/maps, GRANT stripped");
   end;

   --  6. Compromised Broker anti-smuggling: Broker cannot re-transfer Work's
   --     CAP_MEMORY to Web via either Copy or Move.
   declare
      Why : Capability_ABI.Refusal;
      G_Broker : Boolean;
      Rep : M.Message;
      OK  : Boolean;
   begin
      Check (Dom.Mark_Broker (Roots.Domain_Authority, W_Web.Child.Mailbox) = DA.Done,
             "mark Web mailbox reachable by compromised Broker");
      G_Broker := Give_Endpoint (W_Broker.Child.Mailbox, 1, W_Web.Child.Mailbox, Why);
      Check (G_Broker, "give Web endpoint to compromised Broker");

      OK := Send_Cmd (W_Broker.Child.Mailbox, Cmd_Send_Mem_Copy, 1, 0, Rep);
      Check (OK and then Rep.words (0) = 0,
             "compromised Broker Copy of Work CAP_MEMORY to Web refused");

      OK := Send_Cmd (W_Broker.Child.Mailbox, Cmd_Send_Mem_Move, 1, 0, Rep);
      Check (OK and then Rep.words (0) = 0
             and then Rep.words (1) = Capability_ABI.Refusal_Word (Capability_ABI.Cross_Domain_Refused),
             "compromised Broker Move of Work CAP_MEMORY to Web refused (Cross_Domain_Refused)");
   end;

   --  7. Freeze / Unfreeze subtree enforcement.
   declare
      Info_W, Info_C : Dom.Inspection;
      Msg  : M.Message := M.NULL_MESSAGE;
      None : constant IPC.Sent_Handles (1 .. 0) := [];
      Res_W, Res_C : IPC.Call_Result;
      Rep : M.Message;
      OK_W, OK_C : Boolean;
   begin
      Check (Dom.Freeze (Roots.Domain_Authority, D_Work) = DA.Done,
             "Freeze Work subtree");
      Info_W := Dom.Inspect (Roots.Domain_Authority, D_Work);
      Info_C := Dom.Inspect (Roots.Domain_Authority, D_Work_Child);
      Check (Info_W.State = Dom.Frozen and then Info_C.State = Dom.Frozen,
             "Freeze marks both Work and Work_Child Frozen");

      Msg.tag.label := Cmd_Ping;
      Res_W := IPC.Call_With (W_Work.Child.Mailbox, Msg, Deadline_Ms (1_000), None, 0);
      Res_C := IPC.Call_With (W_Work_Child.Child.Mailbox, Msg, Deadline_Ms (1_000), None, 0);
      Check (not Res_W.Answered and then Res_W.Received.Why = Capability_ABI.Domain_Frozen
             and then not Res_C.Answered and then Res_C.Received.Why = Capability_ABI.Domain_Frozen,
             "calls to Frozen Work and Work_Child refused (Domain_Frozen)");

      Check (Dom.Unfreeze (Roots.Domain_Authority, D_Work_Child) = DA.Parent_Not_Active,
             "Unfreeze child while parent Frozen refused (Parent_Not_Active)");
      Check (Dom.Unfreeze (Roots.Domain_Authority, D_Work) = DA.Done
             and then Dom.Unfreeze (Roots.Domain_Authority, D_Work_Child) = DA.Done,
             "Unfreeze Work then Work_Child succeeds");

      OK_W := Send_Cmd (W_Work.Child.Mailbox, Cmd_Ping, Rep => Rep);
      OK_C := Send_Cmd (W_Work_Child.Child.Mailbox, Cmd_Ping, Rep => Rep);
      Check (OK_W and then OK_C and then Rep.words (0) = Pong_Magic,
             "Work and Work_Child resume answering after Unfreeze");
   end;

   --  8. O(1) Revoke subtree + End_For_Domain_Teardown overrides broker adoption.
   declare
      Pre_W, Pre_C, Post_W, Post_C : Dom.Inspection;
      Rep_Pre, Rep_Post : M.Message;
      OK_Pre, OK_Post : Boolean;
      Msg : M.Message := M.NULL_MESSAGE;
      None : constant IPC.Sent_Handles (1 .. 0) := [];
      Res_W, Res_C : IPC.Call_Result;
   begin
      Pre_W := Dom.Inspect (Roots.Domain_Authority, D_Work);
      Pre_C := Dom.Inspect (Roots.Domain_Authority, D_Work_Child);
      OK_Pre := Send_Cmd (W_Broker.Child.Mailbox, Cmd_Read_Mapped_Mem, Rep => Rep_Pre);
      Check (OK_Pre and then Rep_Pre.words (0) = Mem_Secret,
             "Broker still reads Work secret from adopted mapping before Revoke");

      Check (Dom.Revoke (Roots.Domain_Authority, D_Work) = DA.Done,
             "Revoke Work subtree");
      Post_W := Dom.Inspect (Roots.Domain_Authority, D_Work);
      Post_C := Dom.Inspect (Roots.Domain_Authority, D_Work_Child);
      Check (Post_W.State = Dom.Dead and then Post_C.State = Dom.Dead
             and then Post_W.Epoch > Pre_W.Epoch
             and then Post_C.Epoch > Pre_C.Epoch,
             "Revoke marks Work and Work_Child Dead and advances epochs");

      Msg.tag.label := Cmd_Ping;
      Res_W := IPC.Call_With (W_Work.Child.Mailbox, Msg, Deadline_Ms (1_000), None, 0);
      Res_C := IPC.Call_With (W_Work_Child.Child.Mailbox, Msg, Deadline_Ms (1_000), None, 0);
      Check (not Res_W.Answered and then not Res_C.Answered,
             "Revoke invalidates endpoints and kills Work and Work_Child");

      OK_Post := Send_Cmd (W_Broker.Child.Mailbox, Cmd_Read_Mapped_Mem, Rep => Rep_Post);
      Check (OK_Post and then Rep_Post.words (0) = 0,
             "End_For_Domain_Teardown overrides Broker adoption and zeroes mapped page");
   end;

   --  9. TD-9 write-once Set_Domain_Policy guardrails & cross-domain
   --     CuBit.Channels.Open (Lossless duplex channel with thread waker + CAP_MEMORY).
   declare
      W_Sys_Broker : Worker_Record;
      W_Sys_Local  : Worker_Record;
      W_Web_Bridge : Worker_Record;
      Why          : Capability_ABI.Refusal;
      G_OK         : Boolean;
      Rep          : M.Message;
      OK           : Boolean;
   begin
      Spawn_Worker ("dm-sysbrk", DI.System_Domain, Start_Worker => True, Bridge_Sys => False, W => W_Sys_Broker);
      Spawn_Worker ("dm-sysloc", DI.System_Domain, Start_Worker => True, Bridge_Sys => False, W => W_Sys_Local);
      Spawn_Worker ("dm-webbrg", D_Web, Start_Worker => False, Bridge_Sys => False, W => W_Web_Bridge);
      Check (W_Sys_Broker.OK and then W_Sys_Local.OK and then W_Web_Bridge.OK,
             "spawn System Broker, System Local_Only, and Web Bridge workers");

      --  9a. System_Domain endpoint refuses Create_Bridge (must always be Broker).
      Check (Dom.Create_Bridge (Roots.Domain_Authority, W_Sys_Broker.Child.Mailbox, D_Web) = DA.Policy_Conflict,
             "Create_Bridge on System_Domain endpoint refused (Policy_Conflict)");

      --  9b. Local_Only -> Broker_Endpoint succeeds, repeat is idempotent, downgrade refused.
      Check (Dom.Mark_Broker (Roots.Domain_Authority, W_Sys_Broker.Child.Mailbox) = DA.Done,
             "Mark_Broker on System_Domain Local_Only endpoint succeeds");
      Check (Dom.Mark_Broker (Roots.Domain_Authority, W_Sys_Broker.Child.Mailbox) = DA.Done,
             "repeat Mark_Broker on Broker_Endpoint is idempotent");
      Check (Dom.Create_Bridge (Roots.Domain_Authority, W_Sys_Broker.Child.Mailbox, D_Web) = DA.Policy_Conflict,
             "Broker_Endpoint refuses Create_Bridge downgrade (Policy_Conflict)");

      --  9c. Non-System Bridge_Endpoint: same-peer is idempotent, peer clobber & Broker morph refused.
      Check (Dom.Create_Bridge (Roots.Domain_Authority, W_Web_Bridge.Child.Mailbox, D_Broker) = DA.Done,
             "Create_Bridge(Web -> Broker) on Local_Only succeeds");
      Check (Dom.Create_Bridge (Roots.Domain_Authority, W_Web_Bridge.Child.Mailbox, D_Broker) = DA.Done,
             "repeat Create_Bridge with identical peer is idempotent");
      Check (Dom.Create_Bridge (Roots.Domain_Authority, W_Web_Bridge.Child.Mailbox, DI.System_Domain) = DA.Policy_Conflict,
             "Create_Bridge refuses overwriting Bridge_Peer (Policy_Conflict)");
      Check (Dom.Mark_Broker (Roots.Domain_Authority, W_Web_Bridge.Child.Mailbox) = DA.Policy_Conflict,
             "Bridge_Endpoint refuses morphing into Broker_Endpoint (Policy_Conflict)");

      --  9d. Cross-domain CuBit.Channels.Open (Lossless duplex channel sending
      --      signal-only thread waker + CAP_MEMORY):
      --        * Succeeds from D_Broker against System_Domain Broker_Endpoint;
      --        * Refused with Cross_Domain_Refused (surfaced via Kernel_Refusal)
      --          against non-System endpoint (W_Web in slot 1);
      --        * System Local_Only endpoint cannot cross the endpoint membrane.
      G_OK := Give_Endpoint (W_Broker.Child.Mailbox, 2, W_Sys_Broker.Child.Mailbox, Why);
      Check (G_OK, "give System Broker endpoint to D_Broker worker");
      OK := Send_Cmd (W_Broker.Child.Mailbox, Cmd_Open_Channel, 2, 0, Rep);
      Check (OK and then Rep.words (0) = 1,
             "cross-domain Lossless CuBit.Channels.Open succeeds against System Broker_Endpoint");

      OK := Send_Cmd (W_Broker.Child.Mailbox, Cmd_Open_Channel, 1, 0, Rep);
      Check (OK and then Rep.words (0) = 0
             and then Rep.words (1) = Capability_ABI.Refusal_Word (Capability_ABI.Cross_Domain_Refused),
             "cross-domain Lossless CuBit.Channels.Open surfaces Cross_Domain_Refused on non-System endpoint");

      G_OK := Give_Endpoint (W_Broker.Child.Mailbox, 4, W_Sys_Local.Child.Mailbox, Why);
      Check (not G_OK and then Why = Capability_ABI.Cross_Domain_Refused,
             "System Local_Only endpoint refused across domain boundary (Cross_Domain_Refused)");
   end;

   Say (if Passed then "done PASS" else "done FAIL");
   Idle;
end Main;
