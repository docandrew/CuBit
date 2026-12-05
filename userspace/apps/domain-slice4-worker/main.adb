------------------------------------------------------------------------------
--  CuBit Trust Domain Slice 4 worker (CTX-001)
--
--  Runs inside isolated Trust Domains (Work, Personal, Web [Shielded],
--  Vault [Shielded]) under domain-slice4-probe. Exercises:
--    * Direct filesystem confinement vs brokered file-picker Powerbox
--    * Read-Only non-regrantable CAP_MEMORY snapshots from file-picker.app
--    * Forgery refusal on Op_Pick_Headless_Select from non-System domains
--    * Multi-domain ping-pong to trigger kernel Shielded Switch_Controller
--      microarchitectural scrubs and SMT core-scheduling checks.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System; use System;
with System.Storage_Elements; use System.Storage_Elements;

with Domain_Control_ABI;
with Domain_Identities;
with Memory_Object_ABI;
with CuBit.File_Picker_Protocol;
with CuBit.Filesystems;
with CuBit.Handles; use CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Launch_Block;
pragma Unreferenced (CuBit.Launch_Block);
with CuBit.Memory_Loans;
with CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Process_IDs;

procedure Main is
   package DCA renames Domain_Control_ABI;
   package DI  renames Domain_Identities;
   package FPP renames CuBit.File_Picker_Protocol;
   package FS  renames CuBit.Filesystems;
   package IPC renames CuBit.Handles.IPC;
   package MO  renames CuBit.Handles.Memory_Objects;
   package M   renames CuBit.Messages;

   use type FS.File_Handle;
   use type M.Call_Ending;
   use type Memory_Object_ABI.Outcome;

   Cmd_Ping           : constant Unsigned_32 := 16#6201#;
   Cmd_Store_Endpoint : constant Unsigned_32 := 16#6202#;
   Cmd_FS_Open        : constant Unsigned_32 := 16#6203#;
   Cmd_Pick_Open      : constant Unsigned_32 := 16#6204#;
   Cmd_Forge_Select   : constant Unsigned_32 := 16#6205#;

   REPLY_OK  : constant Unsigned_32 := 16#F000#;
   REPLY_ERR : constant Unsigned_32 := 16#F001#;

   --  Endpoint slots: 1 = Filesystem, 2 = File_Picker, 3 = Regrant_Target
   type Ep_Slot is range 1 .. 3;
   Saved_Eps : array (Ep_Slot) of Endpoint := [others => No_Endpoint];

   Read_Only_Grant : constant Rights :=
     (Read | Grant => True, others => False);

   Work_Buf    : CuBit.Memory_Loans.Buffer;
   Work_Buf_OK : Boolean := False;

   function Deadline_Ms (Delta_Ms : Unsigned_64) return Unsigned_64 is
     (CuBit.Monotonic.Milliseconds + Delta_Ms);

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

      case Req.tag.label is
         when Cmd_Ping =>
            Rep.tag := (label => REPLY_OK, length => 2, protocol => 0, ipc => <>, reserved => 0);
            Rep.words := [0 => Req.words (0) + 1, 1 => DI.To_Word (Req.senderDomain), 2 => 0, 3 => 0];
            Sent := IPC.Answer_Current (Who, Rep);

         when Cmd_Store_Endpoint =>
            declare
               Slot_Num : constant Unsigned_64 := Req.words (0);
               Got      : constant IPC.Received_Handles := IPC.Take_Offered (Who, 1);
               Acc      : IPC.Accepted_Endpoint;
            begin
               Rep.tag := (label => REPLY_ERR, length => 0, protocol => 0, ipc => <>, reserved => 0);
               if Slot_Num in Unsigned_64 (Ep_Slot'First) .. Unsigned_64 (Ep_Slot'Last)
                 and then Got.Count = 1
               then
                  Acc := IPC.Accept_Endpoint (IPC.Carried_At (Got, 1));
                  if Acc.OK then
                     Saved_Eps (Ep_Slot (Slot_Num)) := Acc.Value;
                     Rep.tag.label := REPLY_OK;
                  end if;
               end if;
               Sent := IPC.Answer_Current (Who, Rep);
            end;

         when Cmd_FS_Open =>
            declare
               Path_Len : constant Unsigned_64 := Req.words (0);
               Loan     : MO.Memory := MO.No_Memory;
               Addr     : System.Address;
               Mapped   : Unsigned_64;
               Got_M    : Boolean := False;
               FS_Msg   : M.Message;
               FS_Tag   : M.MessageTag;
            begin
               Rep.tag := (label => REPLY_ERR, length => 1, protocol => 0, ipc => <>, reserved => 0);
               if Valid (Saved_Eps (1)) and then Work_Buf_OK and then Path_Len in 1 .. 512 then
                  CuBit.Memory_Loans.Map_Offered
                    (Who, Path_Len, Writable => False, Mem => Loan, Base => Addr,
                     Mapped_Bytes => Mapped, OK => Got_M);
                  if Got_M then
                     declare
                        Src : Storage_Array (1 .. Storage_Offset (Path_Len))
                          with Import, Address => Addr;
                        Dst : Storage_Array (1 .. Storage_Offset (Path_Len))
                          with Import, Address => Work_Buf.Base;
                     begin
                        Dst := Src;
                     end;
                     CuBit.Memory_Loans.Close_Mapped (Loan);
                     FS_Msg := FS.Open_Request (FS.Nonempty_Path_Byte_Count (Path_Len));
                     FS_Tag := CuBit.Memory_Loans.Call_Lending
                       (Saved_Eps (1), FS_Msg, Work_Buf, Writable => False,
                        Deadline => Deadline_Ms (3_000));
                     Rep.tag.label := REPLY_OK;
                     Rep.words (0) := Unsigned_64 (FS_Tag.label);
                     if M.Ending_Of (FS_Tag) = M.Call_Answered
                       and then FS_Tag.label = FS.REPLY_OK
                       and then FS.File_Handle (FS_Msg.words (0)) /= 0
                     then
                        declare
                           Cls : M.Message := FS.Close_Request (FS.File_Handle (FS_Msg.words (0)));
                           Ignore_T : M.MessageTag;
                           pragma Unreferenced (Ignore_T);
                        begin
                           Ignore_T := IPC.Call (Saved_Eps (1), Cls, Deadline_Ms (2_000));
                        end;
                     end if;
                  end if;
               end if;
               Sent := IPC.Answer_Current (Who, Rep);
            end;

         --  Call file-picker Op_Pick_Open, exercise the returned capability
         --  (RO map + Writable refusal + Re-grant refusal) or same-domain path,
         --  and copy bytes/path into probe's offered writable reply page.
         when Cmd_Pick_Open =>
            declare
               Flags    : constant Unsigned_64 := Req.words (0);
               Out_Loan : MO.Memory := MO.No_Memory;
               Out_Addr : System.Address;
               Out_Map  : Unsigned_64;
               Out_OK   : Boolean := False;
               P_Msg    : M.Message := M.NULL_MESSAGE;
               P_Tag    : M.MessageTag;
            begin
               Rep.tag := (label => REPLY_ERR, length => 3, protocol => 0, ipc => <>, reserved => 0);
               CuBit.Memory_Loans.Map_Offered
                 (Who, 4_096, Writable => True, Mem => Out_Loan, Base => Out_Addr,
                  Mapped_Bytes => Out_Map, OK => Out_OK);
               if Valid (Saved_Eps (2)) and then Work_Buf_OK and then Out_OK then
                  P_Msg.tag := (label => FPP.Op_Pick_Open, length => 2,
                                protocol => 0, ipc => <>, reserved => 0);
                  P_Msg.words := [0 => Flags, 1 => 0, 2 => 0, 3 => 0];
                  declare
                     C_Res : constant IPC.Call_Result :=
                       IPC.Call_With
                         (Target   => Saved_Eps (2),
                          Msg      => P_Msg,
                          Deadline => Deadline_Ms (4_000),
                          Handles  => [1 => CuBit.Memory_Loans.Lend (Work_Buf, Writable => True)],
                          Capacity => 1);
                  begin
                     P_Tag := C_Res.Tag;
                     if C_Res.Answered and then M.Ending_Of (P_Tag) = M.Call_Answered then
                        Rep.tag.label := REPLY_OK;
                        Rep.words (0) := Unsigned_64 (P_Tag.label);

                        if P_Tag.label = FPP.Reply_Pick_Snapshot then
                           declare
                              Snap_Size : constant Unsigned_64 := P_Msg.words (0);
                              RO_OK     : Boolean := False;
                              WR_Ref    : Boolean := False;
                              RG_Ref    : Boolean := False;
                              Acc_M     : IPC.Accepted_Memory;
                              S_Mem     : MO.Memory := MO.No_Memory;
                              S_Addr    : System.Address;
                              Copy_N    : Unsigned_64;
                              Ignore_B  : Boolean;
                              pragma Unreferenced (Ignore_B);
                           begin
                              if C_Res.Received.Count = 1 then
                                 Acc_M := IPC.Accept_Memory (IPC.Carried_At (C_Res.Received, 1));
                                 if Acc_M.OK then
                                    S_Mem := Acc_M.Value;
                                    --  1. Read-Only map must succeed and contain exact bytes.
                                    if MO.Map (S_Mem, Writable => False, Address => S_Addr) = Memory_Object_ABI.Done then
                                       RO_OK := True;
                                       Copy_N := Unsigned_64'Min (Snap_Size, 4_096);
                                       if Copy_N > 0 then
                                          declare
                                             Src : Storage_Array (1 .. Storage_Offset (Copy_N))
                                               with Import, Address => S_Addr;
                                             Dst : Storage_Array (1 .. Storage_Offset (Copy_N))
                                               with Import, Address => Out_Addr;
                                          begin
                                             Dst := Src;
                                          end;
                                       end if;
                                       declare
                                          Ignore_U : constant Memory_Object_ABI.Outcome := MO.Unmap (S_Mem);
                                          pragma Unreferenced (Ignore_U);
                                       begin
                                          null;
                                       end;
                                    end if;
                                    --  2. Writable map MUST be refused by kernel!
                                    if MO.Map (S_Mem, Writable => True, Address => S_Addr) /= Memory_Object_ABI.Done then
                                       WR_Ref := True;
                                    else
                                       declare
                                          Ignore_U : constant Memory_Object_ABI.Outcome := MO.Unmap (S_Mem);
                                          pragma Unreferenced (Ignore_U);
                                       begin
                                          null;
                                       end;
                                    end if;
                                    --  3. Re-granting S_Mem via IPC.Call_With MUST be refused!
                                    if Valid (Saved_Eps (3)) then
                                       declare
                                          Try_Msg : M.Message := M.NULL_MESSAGE;
                                          Try_Res : IPC.Call_Result;
                                       begin
                                          Try_Msg.tag := (label => Cmd_Ping, length => 1,
                                                          protocol => 0, ipc => <>, reserved => 0);
                                          Try_Res := IPC.Call_With
                                            (Target   => Saved_Eps (3),
                                             Msg      => Try_Msg,
                                             Deadline => Deadline_Ms (1_000),
                                             Handles  => [1 => IPC.Copied (MO.Copy (S_Mem, Read_Only_Grant))],
                                             Capacity => 0);
                                          RG_Ref := (not Try_Res.Answered);
                                       end;
                                    else
                                       RG_Ref := True;
                                    end if;
                                    Ignore_B := MO.Close (S_Mem);
                                 end if;
                              end if;
                              Rep.words (1) := Snap_Size;
                              Rep.words (2) :=
                                (if RO_OK then Unsigned_64 (1) else 0)
                                or (if WR_Ref then Unsigned_64 (2) else 0)
                                or (if RG_Ref then Unsigned_64 (4) else 0);
                           end;
                        elsif P_Tag.label = FPP.Reply_Pick_Path then
                           declare
                              P_Len : constant Unsigned_64 := Unsigned_64'Min (P_Msg.words (0), 4_096);
                           begin
                              if P_Len > 0 then
                                 declare
                                    Src : Storage_Array (1 .. Storage_Offset (P_Len))
                                      with Import, Address => Work_Buf.Base;
                                    Dst : Storage_Array (1 .. Storage_Offset (P_Len))
                                      with Import, Address => Out_Addr;
                                 begin
                                    Dst := Src;
                                 end;
                              end if;
                              Rep.words (1) := P_Msg.words (0);
                              Rep.words (2) := P_Msg.words (1);  --  Is_RW
                           end;
                        end if;
                     end if;
                  end;
               end if;
               if Out_OK then
                  CuBit.Memory_Loans.Close_Mapped (Out_Loan);
               end if;
               Sent := IPC.Answer_Current (Who, Rep);
            end;

         when Cmd_Forge_Select =>
            declare
               F_Msg : M.Message := M.NULL_MESSAGE;
               F_Tag : M.MessageTag;
               Fake  : constant String := "@nvme:0/domains/vault/seed.txt";
            begin
               Rep.tag := (label => REPLY_ERR, length => 1, protocol => 0, ipc => <>, reserved => 0);
               if Valid (Saved_Eps (2)) and then Work_Buf_OK then
                  declare
                     Dst : String (1 .. Fake'Length) with Import, Address => Work_Buf.Base;
                  begin
                     Dst := Fake;
                  end;
                  F_Msg.tag := (label => FPP.Op_Pick_Headless_Select, length => 4,
                                protocol => 0, ipc => <>, reserved => 0);
                  F_Msg.words := [0 => Req.words (0), 1 => Fake'Length, 2 => 3, 3 => 0];
                  F_Tag := CuBit.Memory_Loans.Call_Lending
                    (Saved_Eps (2), F_Msg, Work_Buf, Writable => False,
                     Deadline => Deadline_Ms (2_000));
                  if M.Ending_Of (F_Tag) = M.Call_Answered then
                     Rep.tag.label := REPLY_OK;
                     Rep.words (0) := Unsigned_64 (F_Tag.label);
                  end if;
               end if;
               Sent := IPC.Answer_Current (Who, Rep);
            end;

         when others =>
            Rep.tag := (label => REPLY_ERR, length => 0, protocol => 0, ipc => <>, reserved => 0);
            Sent := IPC.Answer_Current (Who, Rep);
      end case;

      <<Continue_Loop>>
   end loop;
end Main;
