------------------------------------------------------------------------------
--  CuBit Trust Domain membrane worker (CTX-001)
--
--  Spawned in distinct Trust Domains (Work, Work_Child, Web, Broker) by
--  domain-membrane-probe to test live KVM enforcement of:
--    * senderDomain stamping on memory IPC and register-only r12 fastpath,
--    * CAP_MEMORY lending with automatic RIGHT_GRANT stripping,
--    * anti-smuggling (refusing third-domain CAP_MEMORY Copy/Move),
--    * CAP_ENDPOINT membrane (refusing Local_Only / mismatched-Bridge transfer),
--    * Freeze/Unfreeze blocking and resuming cross-domain IPC,
--    * Revoke + End_For_Domain_Teardown overriding broker adoption & mapping.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System; use System;

with Capability_ABI;
with Domain_Identities;
with Memory_Object_ABI;
with CuBit.Channel_Contracts;
with CuBit.Channel_Protocol;
with CuBit.Channels;
with CuBit.Protocols;
with CuBit.Handles; use CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Launch_Block;
pragma Unreferenced (CuBit.Launch_Block);
with CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Process_IDs;

procedure Main is
   package DI renames Domain_Identities;
   package IPC renames CuBit.Handles.IPC;
   package MO renames CuBit.Handles.Memory_Objects;
   package M renames CuBit.Messages;
   use type Memory_Object_ABI.Outcome;
   use type M.Call_Ending;

   --  Worker command labels (disjoint from kernel labels).
   Cmd_Ping               : constant Unsigned_32 := 16#6001#;
   Cmd_Ping_Fast          : constant Unsigned_32 := 16#6002#;
   Cmd_Store_Endpoint     : constant Unsigned_32 := 16#6003#;
   Cmd_Call_Endpoint      : constant Unsigned_32 := 16#6004#;
   Cmd_Create_Write_Mem   : constant Unsigned_32 := 16#6005#;
   Cmd_Send_Mem_Copy      : constant Unsigned_32 := 16#6006#;
   Cmd_Send_Mem_Move      : constant Unsigned_32 := 16#6007#;
   Cmd_Recv_Mem           : constant Unsigned_32 := 16#6008#;
   Cmd_Read_Mapped_Mem    : constant Unsigned_32 := 16#6009#;
   Cmd_Send_Endpoint_Copy : constant Unsigned_32 := 16#600A#;
   Cmd_Echo_Fast          : constant Unsigned_32 := 16#600B#;
   Cmd_Open_Channel       : constant Unsigned_32 := 16#600C#;

   Test_Duplex_Contract : constant CuBit.Channel_Contracts.Contract :=
     (Element => (Identity  => 16#444D_4348#,
                  Version   => 1,
                  Sizing    => CuBit.Protocols.Fixed_Size,
                  Wire_Size => 64),
      Kind    => CuBit.Channel_Contracts.Duplex,
      Policy  => CuBit.Channel_Contracts.Lossless,
      Pages   => 1,
      Buffers => 1,
      Rule    => CuBit.Channel_Contracts.Copy_Then_Validate);

   Pong_Magic : constant Unsigned_64 := 16#504F_4E47#;

   Read_Write_Grant : constant Rights :=
     (Read | Write | Grant => True, others => False);

   type Ep_Slot is range 1 .. 4;
   Saved_Eps : array (Ep_Slot) of Endpoint := [others => No_Endpoint];

   Saved_Mem    : MO.Memory := MO.No_Memory;
   Saved_Mem_VA : System.Address := System.Null_Address;

   function Deadline_Ms (Delta_Ms : Unsigned_64) return Unsigned_64 is
     (CuBit.Monotonic.Milliseconds + Delta_Ms);

   Req   : M.Message;
   Rep   : M.Message;
   From  : Unsigned_64;
   Who   : M.Process_ID;
   Sent  : Boolean;
   pragma Unreferenced (Sent);
begin
   IPC.Accept_Handles (4);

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
            Rep.words (0) := Pong_Magic;
            Rep.words (1) := DI.To_Word (Req.senderDomain);
            Sent := IPC.Answer_Current (Who, Rep);

         when Cmd_Echo_Fast =>
            Rep.words (0) := Req.words (0) xor 16#FF#;
            Rep.words (1) := DI.To_Word (Req.senderDomain);
            Sent := IPC.Answer_Current (Who, Rep);

         when Cmd_Store_Endpoint =>
            declare
               Idx  : constant Unsigned_64 := Req.words (0);
               Got  : constant IPC.Received_Handles := IPC.Take_Offered (Who, 1);
               Acc  : IPC.Accepted_Endpoint;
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

         when Cmd_Ping_Fast =>
            declare
               Idx : constant Unsigned_64 := Req.words (0);
               Sub : M.Message := M.NULL_MESSAGE;
               Tag : M.MessageTag;
            begin
               if Idx in Unsigned_64 (Ep_Slot'First) .. Unsigned_64 (Ep_Slot'Last)
                 and then Valid (Saved_Eps (Ep_Slot (Idx)))
               then
                  Sub.tag.label := Cmd_Echo_Fast;
                  Sub.tag.length := 1;
                  Sub.words (0) := Req.words (1);
                  --  Wait_Forever plain call uses register-only r12 fastpath.
                  Tag := IPC.Call (Saved_Eps (Ep_Slot (Idx)), Sub, M.Wait_Forever);
                  if M.Ending_Of (Tag) = M.Call_Answered then
                     Rep.words (0) := 1;
                     Rep.words (1) := Sub.words (0);
                     Rep.words (2) := DI.To_Word (Sub.senderDomain);
                     Rep.words (3) := Sub.words (1);
                  end if;
               end if;
            end;
            Sent := IPC.Answer_Current (Who, Rep);

         when Cmd_Call_Endpoint =>
            declare
               Idx  : constant Unsigned_64 := Req.words (0);
               Sub  : M.Message := M.NULL_MESSAGE;
               None : constant IPC.Sent_Handles (1 .. 0) := [];
               Res  : IPC.Call_Result;
            begin
               if Idx in Unsigned_64 (Ep_Slot'First) .. Unsigned_64 (Ep_Slot'Last)
                 and then Valid (Saved_Eps (Ep_Slot (Idx)))
               then
                  Sub.tag.label := Cmd_Ping;
                  Sub.tag.length := 1;
                  Sub.words (0) := 0;
                  Res := IPC.Call_With
                    (Saved_Eps (Ep_Slot (Idx)), Sub, Deadline_Ms (2_000), None, 0);
                  if Res.Answered and then M.Ending_Of (Res.Tag) = M.Call_Answered then
                     Rep.words (0) := 1;
                     Rep.words (1) := DI.To_Word (Sub.senderDomain);
                     Rep.words (2) := Sub.words (0);
                  else
                     Rep.words (0) := 0;
                     Rep.words (1) := Capability_ABI.Refusal_Word (Res.Received.Why);
                  end if;
               end if;
            end;
            Sent := IPC.Answer_Current (Who, Rep);

         when Cmd_Create_Write_Mem =>
            declare
               Mem : MO.Memory;
               VA  : System.Address;
               Outc : Memory_Object_ABI.Outcome;
            begin
               Outc := MO.Create (MO.Own_Process, 1, Writable => True,
                                  Item => Mem, Grant => True);
               if Outc = Memory_Object_ABI.Done then
                  Outc := MO.Map (Mem, Writable => True, Address => VA);
                  if Outc = Memory_Object_ABI.Done then
                     declare
                        Word : Unsigned_64 with Import, Volatile, Address => VA;
                     begin
                        Word := Req.words (0);
                     end;
                     Saved_Mem := Mem;
                     Saved_Mem_VA := VA;
                     Rep.words (0) := 1;
                  end if;
               end if;
            end;
            Sent := IPC.Answer_Current (Who, Rep);

         when Cmd_Send_Mem_Copy =>
            declare
               Idx  : constant Unsigned_64 := Req.words (0);
               Sub  : M.Message := M.NULL_MESSAGE;
               List : constant IPC.Sent_Handles (1 .. 1) :=
                 [1 => IPC.Copied (MO.Copy (Saved_Mem, Read_Write_Grant))];
               Res  : IPC.Call_Result;
            begin
               if Idx in Unsigned_64 (Ep_Slot'First) .. Unsigned_64 (Ep_Slot'Last)
                 and then Valid (Saved_Eps (Ep_Slot (Idx)))
                 and then MO.Valid (Saved_Mem)
               then
                  Sub.tag.label := Cmd_Recv_Mem;
                  Sub.tag.length := 1;
                  Res := IPC.Call_With
                    (Saved_Eps (Ep_Slot (Idx)), Sub, Deadline_Ms (2_000), List, 0);
                  if Res.Answered and then M.Ending_Of (Res.Tag) = M.Call_Answered then
                     Rep.words (0) := 1;
                     Rep.words (1) := Sub.words (1);  --  observed word
                     Rep.words (2) := Sub.words (2);  --  had_grant bit
                     Rep.words (3) := Sub.words (3);  --  receiver's seen senderDomain
                  else
                     Rep.words (0) := 0;
                     Rep.words (1) := Capability_ABI.Refusal_Word (Res.Received.Why);
                  end if;
               end if;
            end;
            Sent := IPC.Answer_Current (Who, Rep);

         when Cmd_Send_Mem_Move =>
            declare
               Idx  : constant Unsigned_64 := Req.words (0);
               Sub  : M.Message := M.NULL_MESSAGE;
               List : constant IPC.Sent_Handles (1 .. 1) :=
                 [1 => IPC.Moved (Saved_Mem)];
               Res  : IPC.Call_Result;
            begin
               if Idx in Unsigned_64 (Ep_Slot'First) .. Unsigned_64 (Ep_Slot'Last)
                 and then Valid (Saved_Eps (Ep_Slot (Idx)))
                 and then MO.Valid (Saved_Mem)
               then
                  Sub.tag.label := Cmd_Recv_Mem;
                  Sub.tag.length := 1;
                  Res := IPC.Call_With
                    (Saved_Eps (Ep_Slot (Idx)), Sub, Deadline_Ms (2_000), List, 0);
                  if Res.Answered and then M.Ending_Of (Res.Tag) = M.Call_Answered then
                     Rep.words (0) := 1;
                  else
                     Rep.words (0) := 0;
                     Rep.words (1) := Capability_ABI.Refusal_Word (Res.Received.Why);
                  end if;
               end if;
            end;
            Sent := IPC.Answer_Current (Who, Rep);

         when Cmd_Recv_Mem =>
            declare
               Got   : constant IPC.Received_Handles := IPC.Take_Offered (Who, 1);
               Acc   : IPC.Accepted_Memory;
               Desc  : IPC.Description;
               Outc  : Memory_Object_ABI.Outcome;
               VA    : System.Address;
            begin
               if Got.Count = 1 then
                  Acc := IPC.Accept_Memory (IPC.Carried_At (Got, 1));
                  if Acc.OK then
                     Desc := IPC.Describe_Word (MO.Word_Of (Acc.Value));
                     Outc := MO.Adopt (Acc.Value);
                     if Outc = Memory_Object_ABI.Done then
                        Outc := MO.Map (Acc.Value, Writable => False, Address => VA);
                        if Outc = Memory_Object_ABI.Done then
                           declare
                              Word : Unsigned_64 with Import, Volatile, Address => VA;
                           begin
                              Saved_Mem := Acc.Value;
                              Saved_Mem_VA := VA;
                              Rep.words (0) := 1;
                              Rep.words (1) := Word;
                              Rep.words (2) :=
                                (if Desc.Current and then Desc.Held.Grant then 1 else 0);
                              Rep.words (3) := DI.To_Word (Req.senderDomain);
                           end;
                        end if;
                     end if;
                  end if;
               end if;
            end;
            Sent := IPC.Answer_Current (Who, Rep);

         when Cmd_Read_Mapped_Mem =>
            declare
               Info : MO.Description;
               Outc : Memory_Object_ABI.Outcome;
            begin
               if Saved_Mem_VA /= System.Null_Address and then MO.Valid (Saved_Mem) then
                  declare
                     Word : Unsigned_64 with Import, Volatile, Address => Saved_Mem_VA;
                  begin
                     Rep.words (0) := Word;
                  end;
                  Outc := MO.Describe (Saved_Mem, Memory_Object_ABI.Handle_View, Info);
                  Rep.words (1) := Memory_Object_ABI.Outcome_Word_Of (Outc);
                  Rep.words (2) := Info.Flags;
               end if;
            end;
            Sent := IPC.Answer_Current (Who, Rep);

         when Cmd_Send_Endpoint_Copy =>
            declare
               Dest_Idx : constant Unsigned_64 := Req.words (0);
               Item_Idx : constant Unsigned_64 := Req.words (1);
               Sub      : M.Message := M.NULL_MESSAGE;
               Res      : IPC.Call_Result;
            begin
               if Dest_Idx in Unsigned_64 (Ep_Slot'First) .. Unsigned_64 (Ep_Slot'Last)
                 and then Item_Idx in Unsigned_64 (Ep_Slot'First) .. Unsigned_64 (Ep_Slot'Last)
                 and then Valid (Saved_Eps (Ep_Slot (Dest_Idx)))
                 and then Valid (Saved_Eps (Ep_Slot (Item_Idx)))
               then
                  declare
                     List : constant IPC.Sent_Handles (1 .. 1) :=
                       [1 => IPC.Copied (Copy (Saved_Eps (Ep_Slot (Item_Idx)), Read_Write))];
                  begin
                     Sub.tag.label := Cmd_Store_Endpoint;
                     Sub.tag.length := 1;
                     Sub.words (0) := 4;
                     Res := IPC.Call_With
                       (Saved_Eps (Ep_Slot (Dest_Idx)), Sub, Deadline_Ms (2_000), List, 0);
                     if Res.Answered and then M.Ending_Of (Res.Tag) = M.Call_Answered then
                        Rep.words (0) := 1;
                     else
                        Rep.words (0) := 0;
                        Rep.words (1) := Capability_ABI.Refusal_Word (Res.Received.Why);
                     end if;
                  end;
               end if;
            end;
            Sent := IPC.Answer_Current (Who, Rep);

         when Cmd_Open_Channel =>
            declare
               use type CuBit.Channels.Open_Result;
               Idx      : constant Unsigned_64 := Req.words (0);
               Ch       : CuBit.Channels.Channel;
               Open_Res : CuBit.Channels.Open_Result := CuBit.Channels.Failed;
               Open_Ref : CuBit.Channel_Protocol.Open_Refusal := CuBit.Channel_Protocol.Unsupported;
               pragma Unreferenced (Open_Ref);
            begin
               if Idx in Unsigned_64 (Ep_Slot'First) .. Unsigned_64 (Ep_Slot'Last)
                 and then Valid (Saved_Eps (Ep_Slot (Idx)))
               then
                  CuBit.Channels.Open
                    (Endpoint  => Saved_Eps (Ep_Slot (Idx)),
                     Item      => Test_Duplex_Contract,
                     This_Side => CuBit.Channels.Producing,
                     C         => Ch,
                     Result    => Open_Res,
                     Refusal   => Open_Ref,
                     Deadline  => Deadline_Ms (2_000));
                  if Open_Res = CuBit.Channels.Opened then
                     Rep.words (0) := 1;
                     CuBit.Channels.Close (Ch);
                  else
                     Rep.words (0) := 0;
                     Rep.words (1) :=
                       (if CuBit.Channels.Kernel_Refused (Ch)
                        then Capability_ABI.Refusal_Word (CuBit.Channels.Kernel_Refusal (Ch))
                        else 0);
                  end if;
               end if;
            end;
            Sent := IPC.Answer_Current (Who, Rep);

         when CuBit.Channel_Protocol.OP_OPEN_PRODUCING =>
            declare
               Is_Open : Boolean;
               Valid_C : Boolean;
               Item    : CuBit.Channel_Contracts.Contract;
               Op_Side : CuBit.Channels.Side;
               Conn    : Unsigned_16;
               Ch      : CuBit.Channels.Channel;
               Ans     : M.Message;
               Ignore  : Unsigned_64;
               pragma Unreferenced (Item, Op_Side, Conn, Ignore);
            begin
               CuBit.Channels.Decode_Open (Req, Is_Open, Valid_C, Item, Op_Side, Conn);
               if Is_Open and then Valid_C then
                  CuBit.Channels.Accept_Open (Who, Req, 1, Ch, Ans);
                  Ignore := CuBit.Channels.Reply_Open (Who, Ans);
                  CuBit.Channels.Close (Ch);
               else
                  Sent := IPC.Answer_Current
                    (Who, CuBit.Channels.Refusal_Reply (CuBit.Channel_Protocol.Unsupported));
               end if;
            end;

         when others =>
            Sent := IPC.Answer_Current (Who, Rep);
      end case;

      <<Continue_Loop>>
   end loop;
end Main;
