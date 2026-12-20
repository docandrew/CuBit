------------------------------------------------------------------------------
--  CuBit Trust Domain ceilings worker (CTX-001, Slice 3)
--
--  Spawned in isolated Trust Domains (Work, Work_Child, Web, Vault) by
--  domain-ceilings-probe. Executes live broker calls against filesystem.svc,
--  netstack.svc, config.svc, and secrets.svc so the probe can assert both
--  positive (allowed inside ceiling) and negative (refused by domain ceiling
--  or partition isolation even with overly-broad process ACLs) outcomes.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System; use System;
with System.Storage_Elements; use System.Storage_Elements;

with Debug_ABI;
with Domain_Control_ABI;
with Domain_Identities;
with CuBit.Config_Protocol;
with CuBit.Deadlines;
with CuBit.Filesystems;
with CuBit.Handles; use CuBit.Handles;
with CuBit.Handles.Debug;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Handles.Startup;
with CuBit.Launch_Block;
pragma Unreferenced (CuBit.Launch_Block);
with CuBit.Memory_Loans;
with CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Net_Channel_Layout;
with CuBit.Process_IDs;
with CuBit.Secrets_Protocol;
with CuBit.Secret_Egress_Protocol;
with CuBit.Secure_Zero;
with CuBit.Startup_Tables;
with CuBit.Threads;
with CuBit.TLS_Protocol;

procedure Main is
   package DCA renames Domain_Control_ABI;
   package DI  renames Domain_Identities;
   package CP  renames CuBit.Config_Protocol;
   package FS  renames CuBit.Filesystems;
   package IPC renames CuBit.Handles.IPC;
   package MO  renames CuBit.Handles.Memory_Objects;
   package M   renames CuBit.Messages;
   package NL  renames CuBit.Net_Channel_Layout;
   package SP  renames CuBit.Secrets_Protocol;
   package SEP renames CuBit.Secret_Egress_Protocol;
   use type DI.Domain_Identity;
   use type FS.Open_Options;
   use type M.Call_Ending;

   --  Worker command labels (disjoint from kernel and broker labels).
   Cmd_Ping           : constant Unsigned_32 := 16#6101#;
   Cmd_Store_Endpoint : constant Unsigned_32 := 16#6102#;
   Cmd_FS_Open        : constant Unsigned_32 := 16#6103#;
   Cmd_Net_Open_UDP   : constant Unsigned_32 := 16#6104#;
   Cmd_Net_Resolve    : constant Unsigned_32 := 16#6105#;
   Cmd_Cfg_Set        : constant Unsigned_32 := 16#6106#;
   Cmd_Cfg_Get        : constant Unsigned_32 := 16#6107#;
   Cmd_Sec_Store      : constant Unsigned_32 := 16#6108#;
   Cmd_Sec_Status     : constant Unsigned_32 := 16#6109#;
   Cmd_Sec_Use        : constant Unsigned_32 := 16#610A#;
   Cmd_Sec_Forget     : constant Unsigned_32 := 16#610B#;
   Cmd_Try_Set_Ceil   : constant Unsigned_32 := 16#610C#;
   Cmd_Sec_Vault_Op   : constant Unsigned_32 := 16#610D#;
   Cmd_Sec_Set_Targets : constant Unsigned_32 := 16#610E#;
   Cmd_Sec_Delegate    : constant Unsigned_32 := 16#610F#;
   Cmd_Sink_Inspect    : constant Unsigned_32 := 16#6110#;
   Cmd_TOCTOU_Attack   : constant Unsigned_32 := 16#6111#;
   Cmd_Try_Debug_Mint  : constant Unsigned_32 := 16#6112#;

   --  SEC-029.2 egress-sink test state (used when worker is spawned as the
   --  System-domain Secret_Egress_Tag sink for live KVM verification).
   Sink_Last_Wire       : Storage_Array (0 .. SEP.Wire_Total_Bytes - 1) := [others => 0];
   Sink_Last_Chan       : Unsigned_64 := 0;
   Sink_Last_Client_PID : Unsigned_64 := 0;
   Sink_Call_Count      : Unsigned_64 := 0;
   Sink_Burned_Mask     : Unsigned_64 := 0;
   Sink_Bad_Count       : Unsigned_64 := 0;

   --  SEC-029.6 multi-CPU TOCTOU shared-loan mutator thread state.
   TOCTOU_Stop  : Boolean := True with Atomic;
   TOCTOU_Flips : Unsigned_64 := 0 with Atomic;
   TOCTOU_Addr  : System.Address := System.Null_Address;

   procedure TOCTOU_Mutator (Arg : Unsigned_64) is
      pragma Unreferenced (Arg);
      type Wire_U8 is array (0 .. SP.Delegate_Request_Bytes - 1) of Unsigned_8;
      Good_Peer : constant String := "mail.example.com";
      Evil_Peer : constant String := "evil.attacker.xy";
      Good_Pfx  : constant String := "A001";
      Evil_Pfx  : constant String := "A" & ASCII.CR & ASCII.LF & "!";
      Phase     : Boolean := False;
      Buf       : Wire_U8 with Import, Volatile, Address => TOCTOU_Addr;
   begin
      while not TOCTOU_Stop loop
         if Phase then
            for I in 1 .. Good_Peer'Length loop
               Buf (SP.Del_Off_Peer + I - 1) := Unsigned_8 (Character'Pos (Good_Peer (I)));
            end loop;
            for I in 1 .. Good_Pfx'Length loop
               Buf (SP.Del_Off_Prefix + I - 1) := Unsigned_8 (Character'Pos (Good_Pfx (I)));
            end loop;
         else
            for I in 1 .. Evil_Peer'Length loop
               Buf (SP.Del_Off_Peer + I - 1) := Unsigned_8 (Character'Pos (Evil_Peer (I)));
            end loop;
            for I in 1 .. Evil_Pfx'Length loop
               Buf (SP.Del_Off_Prefix + I - 1) := Unsigned_8 (Character'Pos (Evil_Pfx (I)));
            end loop;
         end if;
         Phase := not Phase;
         TOCTOU_Flips := TOCTOU_Flips + 1;
      end loop;
   end TOCTOU_Mutator;

   OP_NET_OPEN : constant Unsigned_32 := 16#0420#;
   REPLY_OK    : constant Unsigned_32 := 16#F000#;

   --  Endpoint slots: 1 = Filesystem, 2 = Netstack (badged), 3 = Config, 4 = Secrets
   type Ep_Slot is range 1 .. 4;
   Saved_Eps : array (Ep_Slot) of Endpoint := [others => No_Endpoint];

   --  Shared work buffers (2 pages = 8 KiB, enough for Config, Secrets, Resolve).
   Work_Buf      : CuBit.Memory_Loans.Buffer;
   Work_Buf_OK   : Boolean := False;

   --  Netstack arena (4 buffers * 12 KiB = 12 pages = 48 KiB).
   Arena_Buf     : CuBit.Memory_Loans.Buffer;
   Arena_Ready   : Boolean := False;
   Arena_Handle  : Unsigned_64 := 0;
   Next_Net_Buf  : Unsigned_64 := 0;
   Arena_Buf_Cnt : constant := 4;
   Buf_Stride    : constant := 12 * 1024;  --  4 KiB header + 4 KiB tx + 4 KiB rx

   function Deadline_Ms (Delta_Ms : Unsigned_64) return Unsigned_64 is
     (CuBit.Monotonic.Milliseconds + Delta_Ms);

   procedure Ensure_Net_Arena (OK : out Boolean) is
      Msg : M.Message := M.NULL_MESSAGE;
      Tag : M.MessageTag;
   begin
      if Arena_Ready then
         OK := True;
         return;
      end if;
      OK := False;
      if not Valid (Saved_Eps (2)) then
         return;
      end if;
      CuBit.Memory_Loans.Create_Mapped (12, Arena_Buf, OK);
      if not OK then
         return;
      end if;
      Msg.tag := (label => NL.OP_NET_ARENA, length => 4, protocol => 0, ipc => <>, reserved => 0);
      Msg.words :=
        [0 => 0,
         1 => 0,
         2 => Unsigned_64 (4_096) or Shift_Left (Unsigned_64 (4_096), 32),
         3 => Arena_Buf_Cnt];
      Tag := CuBit.Memory_Loans.Call_Lending
        (Saved_Eps (2), Msg, Arena_Buf, Writable => True, Deadline => Deadline_Ms (3_000));
      if M.Ending_Of (Tag) = M.Call_Answered and then Tag.label = REPLY_OK then
         Arena_Handle := Msg.words (0);
         Arena_Ready := True;
         OK := True;
      else
         OK := False;
      end if;
   end Ensure_Net_Arena;

   procedure Write_U32 (Addr : System.Address; Val : Unsigned_32) is
      W : Unsigned_32 with Import, Address => Addr;
   begin
      W := Val;
   end Write_U32;

   Req  : M.Message;
   Rep  : M.Message;
   From : Unsigned_64;
   Who  : M.Process_ID;
   Sent : Boolean;
   pragma Unreferenced (Sent);
begin
   IPC.Accept_Handles (4);
   CuBit.Memory_Loans.Create_Mapped (2, Work_Buf, Work_Buf_OK);

   loop
      From := IPC.Receive_Request (Req, M.Wait_Forever);
      if From = 0 or else From = Unsigned_64'Last then
         goto Continue_Loop;
      end if;
      Who := CuBit.Process_IDs.From_Word (From);
      Rep := M.NULL_MESSAGE;
      Rep.tag.label := Req.tag.label;
      Rep.tag.length := 4;

      case Req.tag.label is
         when Cmd_Ping =>
            Rep.words (0) := 16#504F_4E47#;
            Rep.words (1) := DI.To_Word (Req.senderDomain);
            Sent := IPC.Answer_Current (Who, Rep);

         when Cmd_Store_Endpoint =>
            declare
               Idx : constant Unsigned_64 := Req.words (0);
               Got : constant IPC.Received_Handles := IPC.Take_Offered (Who, 1);
               Acc : IPC.Accepted_Endpoint;
            begin
               if Idx in Unsigned_64 (Ep_Slot'First) .. Unsigned_64 (Ep_Slot'Last)
                 and then Got.Count = 1
               then
                  Acc := IPC.Accept_Endpoint (IPC.Carried_At (Got, 1));
                  if Acc.OK then
                     Saved_Eps (Ep_Slot (Idx)) := Acc.Value;
                     Rep.words (0) := 1;
                  end if;
               end if;
            end;
            Sent := IPC.Answer_Current (Who, Rep);

         --  words(0) = path_len, words(1) = flags (0 = Read, 1 = Create+Write)
         --  offered read-only memory page carries path bytes at offset 0.
         when Cmd_FS_Open =>
            declare
               Path_Len : constant Unsigned_64 := Req.words (0);
               Mode     : constant Unsigned_64 := Req.words (1);
               Loan     : MO.Memory := MO.No_Memory;
               Src_Addr : System.Address;
               Mapped   : Unsigned_64;
               Got_Mem  : Boolean := False;
               Sub      : M.Message := M.NULL_MESSAGE;
               Tag      : M.MessageTag;
            begin
               if Work_Buf_OK and then Valid (Saved_Eps (1))
                 and then Path_Len in 1 .. 255
               then
                  CuBit.Memory_Loans.Map_Offered
                    (Who, Path_Len, Writable => False, Mem => Loan,
                     Base => Src_Addr, Mapped_Bytes => Mapped, OK => Got_Mem);
                  if Got_Mem then
                     declare
                        Src : String (1 .. Natural (Path_Len)) with Import, Address => Src_Addr;
                        Dst : String (1 .. Natural (Path_Len)) with Import, Address => Work_Buf.Base;
                     begin
                        Dst := Src;
                     end;
                     CuBit.Memory_Loans.Close_Mapped (Loan);

                     Sub := FS.Open_Request
                       (FS.Nonempty_Path_Byte_Count (Path_Len),
                        options => (if Mode = 1 then FS.OPEN_CREATE or FS.OPEN_READ_WRITE
                                    else FS.OPEN_READ_ONLY));
                     Tag := CuBit.Memory_Loans.Call_Lending
                       (Saved_Eps (1), Sub, Work_Buf, Writable => False,
                        Deadline => Deadline_Ms (3_000));
                     Rep.words (1) := Unsigned_64 (Tag.label);
                     if M.Ending_Of (Tag) = M.Call_Answered and then Tag.label = FS.REPLY_OK then
                        Rep.words (0) := 1;
                        --  Close handle immediately so we don't leak FS slots.
                        declare
                           Cls : M.Message := FS.Close_Request (FS.File_Handle (Sub.words (0)));
                           Ignore_T : M.MessageTag;
                        begin
                           Ignore_T := IPC.Call (Saved_Eps (1), Cls, Deadline_Ms (2_000));
                        end;
                     end if;
                  end if;
               end if;
            end;
            Sent := IPC.Answer_Current (Who, Rep);

         --  words(0) = target string length (e.g. "@net:udp:192.168.1.1:80")
         --  words(1) = keep_open (0 = shut immediately, 1 = keep open for conn-cap test)
         --  offered memory page carries target string at offset 0.
         when Cmd_Net_Open_UDP =>
            declare
               Len       : constant Unsigned_64 := Req.words (0);
               Keep_Open : constant Boolean := Req.words (1) /= 0;
               Loan      : MO.Memory := MO.No_Memory;
               Src_Addr  : System.Address;
               Mapped    : Unsigned_64;
               Got_Mem   : Boolean := False;
               OK_Arena  : Boolean := False;
               Slot_Idx  : Unsigned_64;
               Buf_Base  : System.Address;
               Sub       : M.Message := M.NULL_MESSAGE;
               Tag       : M.MessageTag;
            begin
               Ensure_Net_Arena (OK_Arena);
               if OK_Arena and then Len in 1 .. NL.Target_Maximum then
                  CuBit.Memory_Loans.Map_Offered
                    (Who, Len, Writable => False, Mem => Loan,
                     Base => Src_Addr, Mapped_Bytes => Mapped, OK => Got_Mem);
                  if Got_Mem then
                     Slot_Idx := Next_Net_Buf mod Arena_Buf_Cnt;
                     Buf_Base := Arena_Buf.Base + Storage_Offset (Slot_Idx * Buf_Stride);
                     --  Zero header + configure rings.
                     declare
                        Hdr : Storage_Array (1 .. 512) with Import, Address => Buf_Base;
                     begin
                        Hdr := [others => 0];
                     end;
                     Write_U32 (Buf_Base + Storage_Offset (NL.Tx_Size_At), 4_096);
                     Write_U32 (Buf_Base + Storage_Offset (NL.Rx_Size_At), 4_096);
                     Write_U32 (Buf_Base + Storage_Offset (NL.Wait_Bit_At), 0);
                     declare
                        Src : String (1 .. Natural (Len)) with Import, Address => Src_Addr;
                        Dst : String (1 .. Natural (Len))
                          with Import, Address => Buf_Base + Storage_Offset (NL.Target_At);
                     begin
                        Dst := Src;
                     end;
                     CuBit.Memory_Loans.Close_Mapped (Loan);

                     Sub.tag := (label => OP_NET_OPEN, length => Unsigned_8 (Len),
                                 protocol => 0, ipc => <>, reserved => 0);
                     Sub.words := [0 => Arena_Handle, 1 => Slot_Idx, 2 => 0, 3 => 0];
                     Tag := IPC.Call (Saved_Eps (2), Sub, Deadline_Ms (3_000));
                     Rep.words (1) := Unsigned_64 (Tag.label);
                     if M.Ending_Of (Tag) = M.Call_Answered and then Tag.label = REPLY_OK then
                        Rep.words (0) := 1;
                        Rep.words (2) := Sub.words (0);
                        if Keep_Open then
                           Next_Net_Buf := Next_Net_Buf + 1;
                        else
                           --  Shut the UDP channel so its arena buffer is freed immediately.
                           declare
                              Shut : M.Message := M.NULL_MESSAGE;
                              Ignore_T : M.MessageTag;
                           begin
                              Shut.tag := (label => 16#0423#, length => 3,
                                           protocol => 0, ipc => <>, reserved => 0);
                              Shut.words := [0 => Sub.words (0), 1 => 0, 2 => 0, 3 => 0];
                              Ignore_T := IPC.Call (Saved_Eps (2), Shut, Deadline_Ms (2_000));
                           end;
                        end if;
                     end if;
                  end if;
               end if;
            end;
            Sent := IPC.Answer_Current (Who, Rep);

         --  Try OP_NET_RESOLVE for "example.com" on Saved_Eps (2).
         --  Replies words(0)=1 if admitted (even if Resolve_No_Server=7), 0 if refused by ceiling (words(1)=label, words(2)=err_code).
         when Cmd_Net_Resolve =>
            declare
               Host : constant String := "example.com";
               Sub  : M.Message := M.NULL_MESSAGE;
               Tag  : M.MessageTag;
            begin
               if Work_Buf_OK and then Valid (Saved_Eps (2)) then
                  declare
                     Dst : String (1 .. Host'Length)
                       with Import, Address => Work_Buf.Base + Storage_Offset (NL.Target_At);
                  begin
                     Dst := Host;
                  end;
                  Sub.tag := (label => NL.OP_NET_RESOLVE, length => NL.Resolve_Words,
                              protocol => 0, ipc => <>, reserved => 0);
                  Sub.words := [0 => Host'Length, 1 => 0, 2 => 0, 3 => 0];
                  Tag := CuBit.Memory_Loans.Call_Lending
                    (Saved_Eps (2), Sub, Work_Buf, Writable => True, Deadline => Deadline_Ms (3_000));
                  Rep.words (1) := Unsigned_64 (Tag.label);
                  Rep.words (2) := Sub.words (0);
                  --  Admitted if REPLY_OK or Resolve_No_Server (7) (vs 0 = refused by admittedRequest).
                  if M.Ending_Of (Tag) = M.Call_Answered
                    and then (Tag.label = REPLY_OK or else Sub.words (0) = NL.Resolve_No_Server)
                  then
                     Rep.words (0) := 1;
                  end if;
               end if;
            end;
            Sent := IPC.Answer_Current (Who, Rep);

         --  words(0) = key_len, words(1) = val_len; offered page has key || val.
         when Cmd_Cfg_Set =>
            declare
               K_Len   : constant Unsigned_64 := Req.words (0);
               V_Len   : constant Unsigned_64 := Req.words (1);
               Loan    : MO.Memory := MO.No_Memory;
               Src_A   : System.Address;
               Mapped  : Unsigned_64;
               Got_Mem : Boolean := False;
               Sub     : M.Message := M.NULL_MESSAGE;
               Tag     : M.MessageTag;
            begin
               if Work_Buf_OK and then Valid (Saved_Eps (3))
                 and then K_Len in 1 .. CP.Maximum_Key
                 and then V_Len <= CP.Maximum_Value
               then
                  CuBit.Memory_Loans.Map_Offered
                    (Who, K_Len + V_Len, Writable => False, Mem => Loan,
                     Base => Src_A, Mapped_Bytes => Mapped, OK => Got_Mem);
                  if Got_Mem then
                     declare
                        Src : String (1 .. Natural (K_Len + V_Len)) with Import, Address => Src_A;
                        Dst : String (1 .. Natural (K_Len + V_Len)) with Import, Address => Work_Buf.Base;
                     begin
                        Dst := Src;
                     end;
                     CuBit.Memory_Loans.Close_Mapped (Loan);

                     Sub.tag := (label => CP.Operation'Enum_Rep (CP.Set_Value), length => 4,
                                 protocol => 0, ipc => <>, reserved => 0);
                     Sub.words := [0 => 0, 1 => 0, 2 => K_Len, 3 => V_Len];
                     Tag := CuBit.Memory_Loans.Call_Lending
                       (Saved_Eps (3), Sub, Work_Buf, Writable => False,
                        Deadline => Deadline_Ms (3_000));
                     Rep.words (1) := Unsigned_64 (Tag.label);
                     if M.Ending_Of (Tag) = M.Call_Answered and then Tag.label = REPLY_OK then
                        Rep.words (0) := 1;
                     end if;
                  end if;
               end if;
            end;
            Sent := IPC.Answer_Current (Who, Rep);

         --  words(0) = key_len; offered writable page carries key and receives value.
         when Cmd_Cfg_Get =>
            declare
               K_Len   : constant Unsigned_64 := Req.words (0);
               Loan    : MO.Memory := MO.No_Memory;
               Src_A   : System.Address;
               Mapped  : Unsigned_64;
               Got_Mem : Boolean := False;
               Sub     : M.Message := M.NULL_MESSAGE;
               Tag     : M.MessageTag;
            begin
               if Work_Buf_OK and then Valid (Saved_Eps (3))
                 and then K_Len in 1 .. CP.Maximum_Key
               then
                  CuBit.Memory_Loans.Map_Offered
                    (Who, 4_096, Writable => True, Mem => Loan,
                     Base => Src_A, Mapped_Bytes => Mapped, OK => Got_Mem);
                  if Got_Mem then
                     declare
                        Src : String (1 .. Natural (K_Len)) with Import, Address => Src_A;
                        Dst : String (1 .. Natural (K_Len)) with Import, Address => Work_Buf.Base;
                     begin
                        Dst := Src;
                     end;
                     Sub.tag := (label => CP.Operation'Enum_Rep (CP.Get_Value), length => 4,
                                 protocol => 0, ipc => <>, reserved => 0);
                     Sub.words := [0 => 0, 1 => 0, 2 => K_Len, 3 => 0];
                     Tag := CuBit.Memory_Loans.Call_Lending
                       (Saved_Eps (3), Sub, Work_Buf, Writable => True,
                        Deadline => Deadline_Ms (3_000));
                     Rep.words (1) := Unsigned_64 (Tag.label);
                     if M.Ending_Of (Tag) = M.Call_Answered and then Tag.label = REPLY_OK
                       and then Sub.words (0) <= 4_096
                     then
                        Rep.words (0) := 1;
                        Rep.words (2) := Sub.words (0);
                        if Sub.words (0) > 0 then
                           declare
                              V_Len : constant Natural := Natural (Sub.words (0));
                              W_Src : String (1 .. V_Len) with Import, Address => Work_Buf.Base;
                              W_Dst : String (1 .. V_Len) with Import, Address => Src_A;
                           begin
                              W_Dst := W_Src;
                           end;
                        end if;
                     end if;
                     CuBit.Memory_Loans.Close_Mapped (Loan);
                  end if;
               end if;
            end;
            Sent := IPC.Answer_Current (Who, Rep);

         --  Secrets operations: words(0)=name_len, words(1)=val_len (for Store).
         when Cmd_Sec_Store | Cmd_Sec_Status | Cmd_Sec_Use | Cmd_Sec_Forget =>
            declare
               N_Len   : constant Unsigned_64 := Req.words (0);
               V_Len   : constant Unsigned_64 :=
                 (if Req.tag.label = Cmd_Sec_Store then Req.words (1) else 0);
               Loan    : MO.Memory := MO.No_Memory;
               Src_A   : System.Address;
               Mapped  : Unsigned_64;
               Got_Mem : Boolean := False;
               Sub     : M.Message := M.NULL_MESSAGE;
               Tag     : M.MessageTag;
            begin
               if Work_Buf_OK and then Valid (Saved_Eps (4))
                 and then N_Len in 1 .. SP.Maximum_Name_Bytes
                 and then V_Len <= SP.Maximum_Value_Bytes
               then
                  CuBit.Memory_Loans.Map_Offered
                    (Who, 4_096, Writable => (Req.tag.label = Cmd_Sec_Use),
                     Mem => Loan, Base => Src_A, Mapped_Bytes => Mapped, OK => Got_Mem);
                  if Got_Mem then
                     declare
                        Copy_N : constant Natural := Natural (N_Len + V_Len);
                        Src : String (1 .. Copy_N) with Import, Address => Src_A;
                        Dst : String (1 .. Copy_N) with Import, Address => Work_Buf.Base;
                     begin
                        Dst := Src;
                     end;
                     Sub.tag :=
                       (label => (case Req.tag.label is
                                     when Cmd_Sec_Store  => SP.Store_Operation,
                                     when Cmd_Sec_Status => SP.Status_Operation,
                                     when Cmd_Sec_Use    => SP.Use_Operation,
                                     when others         => SP.Forget_Operation),
                        length => 4, protocol => 0, ipc => <>, reserved => 0);
                     Sub.words := [0 => Req.words (2), 1 => 0, 2 => N_Len, 3 => V_Len];
                     Tag := CuBit.Memory_Loans.Call_Lending
                       (Saved_Eps (4), Sub, Work_Buf, Writable => True,
                        Deadline => Deadline_Ms (3_000));
                     Rep.words (1) := Unsigned_64 (Tag.label);
                     Rep.words (2) := Sub.words (0);
                     if M.Ending_Of (Tag) = M.Call_Answered and then Tag.label = SP.Reply_OK then
                        Rep.words (0) := 1;
                        if Req.tag.label = Cmd_Sec_Use and then Sub.words (0) in 1 .. SP.Maximum_Value_Bytes then
                           declare
                              Out_N : constant Natural := Natural (Sub.words (0));
                              W_Src : String (1 .. Out_N) with Import, Address => Work_Buf.Base;
                              W_Dst : String (1 .. Out_N) with Import, Address => Src_A;
                           begin
                              W_Dst := W_Src;
                           end;
                        end if;
                     end if;
                     CuBit.Memory_Loans.Close_Mapped (Loan);
                  end if;
               end if;
            end;
            Sent := IPC.Answer_Current (Who, Rep);

         --  Non-admin attack check: try sending Op_Set_Domain_Ceiling directly
         --  to broker slot words(0) (1=FS, 2=Net, 3=Config, 4=Secrets).
         when Cmd_Try_Set_Ceil =>
            declare
               Idx : constant Unsigned_64 := Req.words (0);
               Dom : constant Unsigned_64 := Req.words (1);
               Sub : M.Message := M.NULL_MESSAGE;
               Tag : M.MessageTag;
            begin
               if Idx in Unsigned_64 (Ep_Slot'First) .. Unsigned_64 (Ep_Slot'Last)
                 and then Valid (Saved_Eps (Ep_Slot (Idx)))
               then
                  Sub.tag := (label => DCA.Op_Set_Domain_Ceiling, length => 3,
                              protocol => 0, ipc => <>, reserved => 0);
                  Sub.words := [0 => Dom, 1 => 0, 2 => 0, 3 => 0];
                  Tag := IPC.Call (Saved_Eps (Ep_Slot (Idx)), Sub, Deadline_Ms (2_000));
                  Rep.words (0) := Unsigned_64 (Tag.label);
               end if;
            end;
            Sent := IPC.Answer_Current (Who, Rep);

         --  Generic CTX-002.2 Safe Deposit Box op forwarding to Saved_Eps (4):
         --  Req.words(0) = op_label (low 32) | (tier << 32)
         --  Req.words(1) = slot_kind, Req.words(2) = key_len, Req.words(3) = kdf_mode
         --  If key_len > 0, offered page carries key material (lent to secrets.svc).
         --  Replies: words(0)=reply_label, words(1)=sub.words(0), words(2)=sub.words(1), words(3)=sub.words(3).
         when Cmd_Sec_Vault_Op =>
            declare
               Op_Lbl   : constant Unsigned_32 := Unsigned_32 (Req.words (0) and 16#FFFF_FFFF#);
               Tier_W   : constant Unsigned_64 := Shift_Right (Req.words (0), 32);
               Slot_W   : constant Unsigned_64 := Req.words (1);
               K_Len    : constant Unsigned_64 := Req.words (2);
               KDF_W    : constant Unsigned_64 := Req.words (3);
               Sub      : M.Message := M.NULL_MESSAGE;
               Tag      : M.MessageTag;
            begin
               if Work_Buf_OK and then Valid (Saved_Eps (4)) then
                  Sub.tag := (label => Op_Lbl, length => 4, protocol => 0, ipc => <>, reserved => 0);
                  Sub.words := [0 => Tier_W, 1 => Slot_W, 2 => K_Len, 3 => KDF_W];
                  if K_Len > 0 and then K_Len <= 256 then
                     declare
                        Loan    : MO.Memory := MO.No_Memory;
                        Src_A   : System.Address;
                        Mapped  : Unsigned_64;
                        Got_Mem : Boolean := False;
                     begin
                        CuBit.Memory_Loans.Map_Offered
                          (Who, 4_096, Writable => False, Mem => Loan, Base => Src_A,
                           Mapped_Bytes => Mapped, OK => Got_Mem);
                        if Got_Mem then
                           declare
                              Src : Storage_Array (1 .. Storage_Offset (K_Len)) with Import, Address => Src_A;
                              Dst : Storage_Array (1 .. Storage_Offset (K_Len)) with Import, Address => Work_Buf.Base;
                           begin
                              Dst := Src;
                           end;
                           CuBit.Memory_Loans.Close_Mapped (Loan);
                           Tag := CuBit.Memory_Loans.Call_Lending
                             (Saved_Eps (4), Sub, Work_Buf, Writable => True,
                              Deadline => Deadline_Ms (4_000));
                           Rep.words := [Unsigned_64 (Tag.label), Sub.words (0), Sub.words (1), Sub.words (3)];
                        end if;
                     end;
                  else
                     Tag := IPC.Call (Saved_Eps (4), Sub, Deadline_Ms (4_000));
                     Rep.words := [Unsigned_64 (Tag.label), Sub.words (0), Sub.words (1), Sub.words (3)];
                  end if;
               end if;
            end;
            Sent := IPC.Answer_Current (Who, Rep);

         --  SEC-029.2: Forward Set_Egress_Targets_Operation to secrets.svc.
         --  Req.words = [tier, name_len, target_count, need_bytes]
         when Cmd_Sec_Set_Targets =>
            declare
               Need : constant Unsigned_64 := Req.words (3);
               Loan : MO.Memory := MO.No_Memory;
               Src_A : System.Address;
               Mapped : Unsigned_64;
               Got_Mem : Boolean := False;
               Sub : M.Message := M.NULL_MESSAGE;
               Tag : M.MessageTag;
            begin
               if Work_Buf_OK and then Valid (Saved_Eps (4)) and then Need in 1 .. 4_096 then
                  CuBit.Memory_Loans.Map_Offered
                    (Who, 4_096, Writable => False, Mem => Loan, Base => Src_A,
                     Mapped_Bytes => Mapped, OK => Got_Mem);
                  if Got_Mem then
                     declare
                        Src : Storage_Array (1 .. Storage_Offset (Need)) with Import, Address => Src_A;
                        Dst : Storage_Array (1 .. Storage_Offset (Need)) with Import, Address => Work_Buf.Base;
                     begin
                        Dst := Src;
                     end;
                     CuBit.Memory_Loans.Close_Mapped (Loan);
                     Sub.tag := (label => SP.Set_Egress_Targets_Operation, length => 4,
                                 protocol => 0, ipc => <>, reserved => 0);
                     Sub.words := [Req.words (0), Req.words (1), Req.words (2), 0];
                     Tag := CuBit.Memory_Loans.Call_Lending
                       (Saved_Eps (4), Sub, Work_Buf, Writable => False,
                        Deadline => Deadline_Ms (3_000));
                     Rep.words := [Unsigned_64 (Tag.label), Sub.words (0), 0, 0];
                  end if;
               end if;
            end;
            Sent := IPC.Answer_Current (Who, Rep);

         --  SEC-029.2: Forward Delegate_Egress_Operation to secrets.svc.
         --  Req.words = [tier, transport_role, channel_id, req_bytes]
         when Cmd_Sec_Delegate =>
            declare
               Need : constant Unsigned_64 := Req.words (3);
               Loan : MO.Memory := MO.No_Memory;
               Src_A : System.Address;
               Mapped : Unsigned_64;
               Got_Mem : Boolean := False;
               Sub : M.Message := M.NULL_MESSAGE;
               Tag : M.MessageTag;
            begin
               if Work_Buf_OK and then Valid (Saved_Eps (4))
                 and then Need = Unsigned_64 (SP.Delegate_Request_Bytes)
               then
                  CuBit.Memory_Loans.Map_Offered
                    (Who, 4_096, Writable => False, Mem => Loan, Base => Src_A,
                     Mapped_Bytes => Mapped, OK => Got_Mem);
                  if Got_Mem then
                     declare
                        Src : Storage_Array (1 .. Storage_Offset (Need)) with Import, Address => Src_A;
                        Dst : Storage_Array (1 .. Storage_Offset (Need)) with Import, Address => Work_Buf.Base;
                     begin
                        Dst := Src;
                     end;
                     CuBit.Memory_Loans.Close_Mapped (Loan);
                     Sub.tag := (label => SP.Delegate_Egress_Operation, length => 4,
                                 protocol => 0, ipc => <>, reserved => 0);
                     Sub.words := [Req.words (0), Req.words (1), Req.words (2), Need];
                     Tag := CuBit.Memory_Loans.Call_Lending
                       (Saved_Eps (4), Sub, Work_Buf, Writable => False,
                        Deadline => Deadline_Ms (3_000));
                     Rep.words := [Unsigned_64 (Tag.label), Sub.words (0), 0, 0];
                  end if;
               end if;
            end;
            Sent := IPC.Answer_Current (Who, Rep);

         --  SEC-029.2: Egress sink handler (accepts Secret_Egress_Tag push
         --  directly from secrets.svc, verifies authorityTag + System_Domain,
         --  scrubs shared loan, enforces one-shot channel burn).
         when SEP.Write_Delegated_Secret_Operation =>
            declare
               Chan_ID  : constant Unsigned_64 := Req.words (0);
               Cli_PID  : constant Unsigned_64 := Req.words (1);
               Wire_Len : constant Unsigned_64 := Req.words (2);
               Loan     : MO.Memory := MO.No_Memory;
               Src_A    : System.Address := System.Null_Address;
               Mapped   : Unsigned_64 := 0;
               Got_Mem  : Boolean := False;
               Ans      : M.Message := M.NULL_MESSAGE;
            begin
               if Req.authorityTag /= SEP.Secret_Egress_Tag
                 or else Req.senderDomain /= DI.System_Domain
               then
                  Ans.tag := (label => SEP.Reply_Error, length => 1, protocol => 0, ipc => <>, reserved => 0);
                  Ans.words (0) := Unsigned_64 (SEP.Egress_Error'Enum_Rep (SEP.Err_Unauthorized));
               elsif Wire_Len /= Unsigned_64 (SEP.Wire_Total_Bytes) or else Chan_ID not in 1 .. 63 then
                  Ans.tag := (label => SEP.Reply_Error, length => 1, protocol => 0, ipc => <>, reserved => 0);
                  Ans.words (0) := Unsigned_64 (SEP.Egress_Error'Enum_Rep (SEP.Err_Malformed));
               else
                  CuBit.Memory_Loans.Map_Offered
                    (Who, Wire_Len, Writable => True, Mem => Loan, Base => Src_A,
                     Mapped_Bytes => Mapped, OK => Got_Mem);
                  if not Got_Mem then
                     Ans.tag := (label => SEP.Reply_Error, length => 1, protocol => 0, ipc => <>, reserved => 0);
                     Ans.words (0) := Unsigned_64 (SEP.Egress_Error'Enum_Rep (SEP.Err_Malformed));
                  else
                     declare
                        Bit : constant Unsigned_64 := Shift_Left (Unsigned_64 (1), Natural (Chan_ID));
                        Src : Storage_Array (0 .. SEP.Wire_Total_Bytes - 1)
                          with Import, Address => Src_A;
                     begin
                        if (Sink_Burned_Mask and Bit) /= 0 then
                           CuBit.Secure_Zero.Wipe_Span (Src_A, SEP.Wire_Total_Bytes);
                           CuBit.Memory_Loans.Close_Mapped (Loan);
                           Ans.tag := (label => SEP.Reply_Error, length => 1, protocol => 0, ipc => <>, reserved => 0);
                           Ans.words (0) := Unsigned_64 (SEP.Egress_Error'Enum_Rep (SEP.Err_Already_Used));
                        else
                           Sink_Burned_Mask     := Sink_Burned_Mask or Bit;
                           Sink_Last_Wire       := Src;
                           Sink_Last_Chan       := Chan_ID;
                           Sink_Last_Client_PID := Cli_PID;
                           Sink_Call_Count      := Sink_Call_Count + 1;
                           --  SEC-029.6 TOCTOU invariant check: reject any packet whose
                           --  peer starts with 'e' ("evil...") or whose prefix has CR/LF!
                           declare
                              Pfx_Len : constant Natural :=
                                Natural (Unsigned_16 (Src (4)) or Shift_Left (Unsigned_16 (Src (5)), 8));
                              Bad     : Boolean := (Src (SEP.Off_Peer) = Character'Pos ('e'));
                           begin
                              for K in 0 .. Natural'Min (Pfx_Len, SEP.Maximum_Prefix_Bytes) - 1 loop
                                 if Src (SEP.Off_Prefix + Storage_Offset (K)) = 10
                                   or else Src (SEP.Off_Prefix + Storage_Offset (K)) = 13
                                 then
                                    Bad := True;
                                 end if;
                              end loop;
                              if Bad then
                                 Sink_Bad_Count := Sink_Bad_Count + 1;
                              end if;
                           end;
                           CuBit.Secure_Zero.Wipe_Span (Src_A, SEP.Wire_Total_Bytes);
                           CuBit.Memory_Loans.Close_Mapped (Loan);
                           Ans.tag := (label => SEP.Reply_OK, length => 1, protocol => 0, ipc => <>, reserved => 0);
                           Ans.words (0) := Unsigned_64 (SEP.Wire_Total_Bytes);
                        end if;
                     end;
                  end if;
               end if;
               Sent := IPC.Answer_Current (Who, Ans);
            end;

         when Cmd_Sink_Inspect =>
            declare
               Loan    : MO.Memory := MO.No_Memory;
               Dst_A   : System.Address := System.Null_Address;
               Mapped  : Unsigned_64 := 0;
               Got_Mem : Boolean := False;
            begin
               CuBit.Memory_Loans.Map_Offered
                 (Who, 4_096, Writable => True, Mem => Loan, Base => Dst_A,
                  Mapped_Bytes => Mapped, OK => Got_Mem);
               if Got_Mem then
                  declare
                     Dst : Storage_Array (0 .. SEP.Wire_Total_Bytes - 1)
                       with Import, Address => Dst_A;
                  begin
                     Dst := Sink_Last_Wire;
                  end;
                  CuBit.Memory_Loans.Close_Mapped (Loan);
                  Rep.words := [Sink_Last_Chan, Sink_Last_Client_PID, Sink_Call_Count, Sink_Bad_Count];
               end if;
            end;
            Sent := IPC.Answer_Current (Who, Rep);

         --  SEC-029.6: Multi-CPU concurrent TOCTOU shared-loan mutation attack.
         --  words(0) = tier, words(1) = base channel_id, words(2) = iterations (<= 40).
         when Cmd_TOCTOU_Attack =>
            declare
               Tier_W   : constant Unsigned_64 := Req.words (0);
               Base_Ch  : constant Unsigned_64 := Req.words (1);
               Iters    : constant Natural := Natural (Unsigned_64'Min (Req.words (2), 40));
               type Wire_U8 is array (0 .. SP.Delegate_Request_Bytes - 1) of Unsigned_8;
               Buf      : Wire_U8 with Import, Address => Work_Buf.Base;
               Nm       : constant String := "mail/imap";
               Pr       : constant String := "mail.example.com";
               Pfx      : constant String := "A001";
               Usr      : constant String := "user";
               Sfx      : constant String := ASCII.CR & ASCII.LF;
               TH       : CuBit.Threads.Thread_Handle := CuBit.Threads.No_Thread;
               Started, Exited : Boolean := False;
               Acc_Cnt, Ref_Cnt : Unsigned_64 := 0;
               Sub      : M.Message;
               Tag      : M.MessageTag;
            begin
               if Work_Buf_OK and then Valid (Saved_Eps (4)) and then Iters > 0 then
                  Buf := [others => 0];
                  Buf (0) := 16#E1#; Buf (1) := 16#03#; --  993 LE
                  Buf (2) := 0; --  Template_IMAP_Login
                  Buf (3) := Unsigned_8 (Nm'Length);
                  Buf (4) := Unsigned_8 (Pr'Length);
                  Buf (5) := Unsigned_8 (Sfx'Length);
                  Buf (6) := Unsigned_8 (Pfx'Length); Buf (7) := 0;
                  Buf (8) := Unsigned_8 (Usr'Length); Buf (9) := 0;
                  for I in 1 .. Nm'Length loop Buf (SP.Del_Off_Name + I - 1) := Unsigned_8 (Character'Pos (Nm (I))); end loop;
                  for I in 1 .. Pr'Length loop Buf (SP.Del_Off_Peer + I - 1) := Unsigned_8 (Character'Pos (Pr (I))); end loop;
                  for I in 1 .. Pfx'Length loop Buf (SP.Del_Off_Prefix + I - 1) := Unsigned_8 (Character'Pos (Pfx (I))); end loop;
                  for I in 1 .. Usr'Length loop Buf (SP.Del_Off_Inner_Prefix + I - 1) := Unsigned_8 (Character'Pos (Usr (I))); end loop;
                  for I in 1 .. Sfx'Length loop Buf (SP.Del_Off_Suffix + I - 1) := Unsigned_8 (Character'Pos (Sfx (I))); end loop;

                  TOCTOU_Addr  := Work_Buf.Base;
                  TOCTOU_Flips := 0;
                  TOCTOU_Stop  := False;
                  CuBit.Threads.Start_Managed (TOCTOU_Mutator'Unrestricted_Access, 0, TH, Started);

                  for K in 0 .. Iters - 1 loop
                     Sub := M.NULL_MESSAGE;
                     Sub.tag := (label => SP.Delegate_Egress_Operation, length => 4,
                                 protocol => 0, ipc => <>, reserved => 0);
                     Sub.words :=
                       [Tier_W, CuBit.TLS_Protocol.Service_Role,
                        Base_Ch + Unsigned_64 (K), Unsigned_64 (SP.Delegate_Request_Bytes)];
                     Tag := CuBit.Memory_Loans.Call_Lending
                       (Saved_Eps (4), Sub, Work_Buf, Writable => False,
                        Deadline => Deadline_Ms (3_000));
                     if M.Ending_Of (Tag) = M.Call_Answered then
                        if Tag.label = SP.Reply_OK then
                           Acc_Cnt := Acc_Cnt + 1;
                        else
                           Ref_Cnt := Ref_Cnt + 1;
                        end if;
                     end if;
                  end loop;

                  TOCTOU_Stop := True;
                  if Started then
                     CuBit.Threads.Join
                       (TH, CuBit.Deadlines.At_Monotonic (Deadline_Ms (3_000)), Exited);
                  end if;
                  Rep.words := [Acc_Cnt + Ref_Cnt, Acc_Cnt, Ref_Cnt, TOCTOU_Flips];
               end if;
            end;
            Sent := IPC.Answer_Current (Who, Rep);

         --  SEC-029.6: Attempt unauthorized kernel Debug.Mint targeting another PID.
         when Cmd_Try_Debug_Mint =>
            declare
               Self_P : constant Process :=
                 CuBit.Handles.Startup.Process_Named (CuBit.Startup_Tables.Self_Process_Text);
               Tgt    : constant CuBit.Process_IDs.Process_ID :=
                 CuBit.Process_IDs.From_Word (Req.words (0));
               Res    : constant CuBit.Handles.Debug.Mint_Result :=
                 CuBit.Handles.Debug.Mint (Self_P, Debug_ABI.Observe, Tgt);
            begin
               Rep.words (0) := (if Res.Minted then 1 else 0);
               if not Res.Minted then
                  Rep.words (1) := Res.Why_Word;
               end if;
            end;
            Sent := IPC.Answer_Current (Who, Rep);

         when others =>
            Rep.words (0) := 0;
            Sent := IPC.Answer_Current (Who, Rep);
      end case;

      <<Continue_Loop>>
   end loop;
end Main;
