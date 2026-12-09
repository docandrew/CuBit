------------------------------------------------------------------------------
--  CuBit Broker File Picker ("Powerbox", CTX-001 Slice 4)
--
--  Runs in System_Domain as a kernel Broker_Endpoint. Mediates single-file
--  open/share requests from any Trust Domain without ever giving the caller
--  directory browsing authority outside its Domain_Ceiling.
--
--  All handoff decisions pass through the SPARK level-2 proved
--  File_Picker_Policy.Evaluate_Pick:
--    * Same-domain pick  -> Reply_Pick_Path (single path inside caller's domain)
--    * Cross-domain pick -> Reply_Pick_Snapshot (immutable Read-Only CAP_MEMORY
--                           snapshot of the one chosen file; NO Grant, NO Write,
--                           NO directory visibility)
--    * High -> Low without Guard, frozen domain, or unconfirmed -> Reply_Pick_Denied
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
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
with File_Picker_Policy;

procedure Main is
   package DCA renames Domain_Control_ABI;
   package DI  renames Domain_Identities;
   package FP  renames File_Picker_Policy;
   package FPP renames CuBit.File_Picker_Protocol;
   package FS  renames CuBit.Filesystems;
   package IPC renames CuBit.Handles.IPC;
   package MO  renames CuBit.Handles.Memory_Objects;
   package M   renames CuBit.Messages;

   use type DI.Domain_Identity;
   use type FP.Pick_Outcome;
   use type FPP.Pick_Flags;
   use type FS.File_Handle;
   use type M.Call_Ending;
   use type Memory_Object_ABI.Outcome;

   Read_Only_No_Grant : constant Rights :=
     (Read => True, others => False);

   --  Optional wired endpoints (slot 1 = Filesystem, slot 2 = Procmgr/TrustMap).
   Cmd_Bind_Endpoint : constant Unsigned_32 := 16#D30E#;
   FS_Ep             : Endpoint := No_Endpoint;
   Procmgr_Ep        : Endpoint := No_Endpoint;
   pragma Warnings (Off, Procmgr_Ep);

   --  Pending user selection (populated by trusted UI click or by System-domain
   --  Op_Pick_Headless_Select for automated live KVM testing).
   type Pending_Selection is record
      Ready          : Boolean := False;
      Confirmed      : Boolean := False;
      Guard_Approved : Boolean := False;
      Source_Domain  : DI.Domain_Identity := DI.No_Domain;
      Source_Rank    : FP.Classification_Rank := FP.Unranked_Peer;
      Source_Frozen  : Boolean := False;
      Dest_Rank      : FP.Classification_Rank := FP.Unranked_Peer;
      Dest_Frozen    : Boolean := False;
      Path_Len       : Natural range 0 .. FPP.Max_Path_Bytes := 0;
      Path           : String (1 .. FPP.Max_Path_Bytes) := [others => ' '];
   end record;

   Selection : Pending_Selection;

   --  Reusable 2-page IO loan buffer for filesystem reads.
   IO_Buf    : CuBit.Memory_Loans.Buffer;
   IO_Buf_OK : Boolean := False;

   function Deadline_Ms (Delta_Ms : Unsigned_64) return Unsigned_64 is
     (CuBit.Monotonic.Milliseconds + Delta_Ms);

   --  Read file at Path from FS_Ep into a newly created CAP_MEMORY object
   --  suitable for deriving a Read-Only immutable snapshot to the caller.
   procedure Build_File_Snapshot
     (Path       : String;
      Mem_Out    : out MO.Memory;
      Size_Out   : out Unsigned_64;
      OK         : out Boolean)
   is
      Msg        : M.Message;
      Tag        : M.MessageTag;
      Handle     : FS.File_Handle := 0;
      File_Size  : Unsigned_64 := 0;
      Pages      : Unsigned_64 := 1;
      Map_Addr   : System.Address := System.Null_Address;
      Offset     : Unsigned_64 := 0;
      Chunk_Max  : constant Unsigned_64 := 8_192;
      Ignore_B   : Boolean;
      pragma Unreferenced (Ignore_B);
   begin
      Mem_Out := MO.No_Memory;
      Size_Out := 0;
      OK := False;
      if not IO_Buf_OK or else not Valid (FS_Ep)
        or else Path'Length not in 1 .. FPP.Max_Path_Bytes
      then
         return;
      end if;

      declare
         Dst : String (1 .. Path'Length) with Import, Address => IO_Buf.Base;
      begin
         Dst := Path;
      end;

      Msg := FS.Open_Request
        (FS.Nonempty_Path_Byte_Count (Path'Length), options => FS.OPEN_READ_ONLY);
      Tag := CuBit.Memory_Loans.Call_Lending
        (FS_Ep, Msg, IO_Buf, Writable => False, Deadline => Deadline_Ms (3_000));
      if M.Ending_Of (Tag) /= M.Call_Answered or else Tag.label /= FS.REPLY_OK then
         return;
      end if;

      Handle := FS.File_Handle (Msg.words (0));
      File_Size := Msg.words (1);
      if Handle = 0 or else File_Size > FPP.Max_Snapshot_Bytes then
         if Handle /= 0 then
            Msg := FS.Close_Request (Handle);
            Tag := IPC.Call (FS_Ep, Msg, Deadline_Ms (2_000));
         end if;
         return;
      end if;

      Pages := (if File_Size = 0 then 1 else (File_Size + 4_095) / 4_096);
      if MO.Create (MO.Own_Process, Memory_Object_ABI.Page_Count (Pages),
                    Writable => True, Item => Mem_Out, Grant => True) /= Memory_Object_ABI.Done
      then
         Msg := FS.Close_Request (Handle);
         Tag := IPC.Call (FS_Ep, Msg, Deadline_Ms (2_000));
         return;
      end if;
      if MO.Map (Mem_Out, Writable => True, Address => Map_Addr) /= Memory_Object_ABI.Done then
         Ignore_B := MO.Close (Mem_Out);
         Mem_Out := MO.No_Memory;
         Msg := FS.Close_Request (Handle);
         Tag := IPC.Call (FS_Ep, Msg, Deadline_Ms (2_000));
         return;
      end if;

      while Offset < File_Size loop
         declare
            Want : constant Unsigned_64 := Unsigned_64'Min (Chunk_Max, File_Size - Offset);
            Got  : Unsigned_64;
         begin
            Msg := FS.Read_At_Request (Handle, count => Want, offset => Offset);
            Tag := CuBit.Memory_Loans.Call_Lending
              (FS_Ep, Msg, IO_Buf, Writable => True, Deadline => Deadline_Ms (3_000));
            if M.Ending_Of (Tag) /= M.Call_Answered or else Tag.label /= FS.REPLY_OK then
               declare
                  Ignore_U : constant Memory_Object_ABI.Outcome := MO.Unmap (Mem_Out);
                  pragma Unreferenced (Ignore_U);
               begin
                  null;
               end;
               Ignore_B := MO.Close (Mem_Out);
               Mem_Out := MO.No_Memory;
               Msg := FS.Close_Request (Handle);
               Tag := IPC.Call (FS_Ep, Msg, Deadline_Ms (2_000));
               return;
            end if;
            Got := Msg.words (0);
            if Got = 0 or else Offset + Got > File_Size then
               exit;
            end if;
            declare
               Src : Storage_Array (1 .. Storage_Offset (Got))
                 with Import, Address => IO_Buf.Base;
               Dst : Storage_Array (1 .. Storage_Offset (Got))
                 with Import, Address => Map_Addr + Storage_Offset (Offset);
            begin
               Dst := Src;
            end;
            Offset := Offset + Got;
         end;
      end loop;

      Msg := FS.Close_Request (Handle);
      Tag := IPC.Call (FS_Ep, Msg, Deadline_Ms (2_000));
      pragma Unreferenced (Tag);
      --  Unmap our writable view before handing Read-Only snapshot to caller.
      declare
         Ignore_U : constant Memory_Object_ABI.Outcome := MO.Unmap (Mem_Out);
         pragma Unreferenced (Ignore_U);
      begin
         null;
      end;
      Size_Out := Offset;
      OK := True;
   end Build_File_Snapshot;

   Req  : M.Message;
   Rep  : M.Message;
   From : Unsigned_64;
   Who  : M.Process_ID;
   Sent : Boolean;
   pragma Unreferenced (Sent);
begin
   IPC.Accept_Handles (4);
   CuBit.Memory_Loans.Create_Mapped (2, IO_Buf, IO_Buf_OK);

   loop
      From := IPC.Receive_Request (Req, M.Wait_Forever);
      if From = 0 or else From = Unsigned_64'Last then
         goto Continue_Loop;
      end if;
      Who := CuBit.Process_IDs.From_Word (From);
      Rep := M.NULL_MESSAGE;

      case Req.tag.label is
         --  System-domain wiring: bind Filesystem (1) or Procmgr (2) endpoint.
         when Cmd_Bind_Endpoint =>
            declare
               Is_Sys : constant Boolean :=
                 Req.senderDomain = DI.No_Domain or else Req.senderDomain = DI.System_Domain;
               Slot : constant Unsigned_64 := Req.words (0);
               Got  : constant IPC.Received_Handles := IPC.Take_Offered (Who, 1);
               Acc  : IPC.Accepted_Endpoint;
            begin
               Rep.tag := (label => DCA.Reply_Broker_Denied, length => 0,
                           protocol => 0, ipc => <>, reserved => 0);
               if Is_Sys and then Got.Count = 1 then
                  Acc := IPC.Accept_Endpoint (IPC.Carried_At (Got, 1));
                  if Acc.OK then
                     if Slot = 1 then
                        FS_Ep := Acc.Value;
                        Rep.tag.label := DCA.Reply_Broker_OK;
                     elsif Slot = 2 then
                        Procmgr_Ep := Acc.Value;
                        Rep.tag.label := DCA.Reply_Broker_OK;
                     end if;
                  end if;
               end if;
               Sent := IPC.Answer_Current (Who, Rep);
            end;

         --  System-domain trusted UI / automated test selection hook:
         --    words(0) = Source_Domain word
         --    words(1) = Path_Length
         --    words(2) = flags: bit 0 = Confirmed, bit 1 = Guard_Approved,
         --               bit 2 = Source_Frozen, bit 3 = Dest_Frozen
         --    words(3) = Source_Rank (bits 0..7) | (Dest_Rank << 8)
         --    offered RO page carries the chosen file path at offset 0.
         when FPP.Op_Pick_Headless_Select =>
            declare
               Is_Sys : constant Boolean :=
                 Req.senderDomain = DI.No_Domain or else Req.senderDomain = DI.System_Domain;
               P_Len  : constant Unsigned_64 := Req.words (1);
               Flags  : constant Unsigned_64 := Req.words (2);
               Ranks  : constant Unsigned_64 := Req.words (3);
               Loan   : MO.Memory := MO.No_Memory;
               Addr   : System.Address;
               Mapped : Unsigned_64;
               Got_M  : Boolean := False;
            begin
               Rep.tag := (label => DCA.Reply_Broker_Denied, length => 0,
                           protocol => 0, ipc => <>, reserved => 0);
               if Is_Sys and then P_Len in 1 .. FPP.Max_Path_Bytes then
                  CuBit.Memory_Loans.Map_Offered
                    (Who, P_Len, Writable => False, Mem => Loan, Base => Addr,
                     Mapped_Bytes => Mapped, OK => Got_M);
                  if Got_M then
                     declare
                        Src : String (1 .. Natural (P_Len)) with Import, Address => Addr;
                     begin
                        Selection := (others => <>);
                        Selection.Ready := True;
                        Selection.Source_Domain := DI.From_Word (Req.words (0));
                        Selection.Confirmed := (Flags and 1) /= 0;
                        Selection.Guard_Approved := (Flags and 2) /= 0;
                        Selection.Source_Frozen := (Flags and 4) /= 0;
                        Selection.Dest_Frozen := (Flags and 8) /= 0;
                        if (Ranks and 16#FF#) <= Unsigned_64 (FP.Classification_Rank'Last) then
                           Selection.Source_Rank := FP.Classification_Rank (Ranks and 16#FF#);
                        end if;
                        if (Shift_Right (Ranks, 8) and 16#FF#) <=
                           Unsigned_64 (FP.Classification_Rank'Last)
                        then
                           Selection.Dest_Rank :=
                             FP.Classification_Rank (Shift_Right (Ranks, 8) and 16#FF#);
                        end if;
                        Selection.Path_Len := Natural (P_Len);
                        Selection.Path (1 .. Natural (P_Len)) := Src;
                     end;
                     CuBit.Memory_Loans.Close_Mapped (Loan);
                     Rep.tag.label := DCA.Reply_Broker_OK;
                  end if;
               end if;
               Sent := IPC.Answer_Current (Who, Rep);
            end;

         --  Client pick request from ANY Trust Domain:
         --    words(0) = Pick_Flags (bit 0 = Request_Write)
         when FPP.Op_Pick_Open =>
            declare
               Caller_Dom : constant DI.Domain_Identity :=
                 (if Req.senderDomain = DI.No_Domain then DI.System_Domain else Req.senderDomain);
               Req_Write  : constant Boolean :=
                 (FPP.Pick_Flags (Req.words (0)) and FPP.Pick_Request_Write) /= 0;
               Pol_Req    : FP.Pick_Request;
               Decision   : FP.Pick_Outcome;
               Snap_Mem   : MO.Memory := MO.No_Memory;
               Snap_Size  : Unsigned_64 := 0;
               Snap_OK    : Boolean := False;
               Ignore_B   : Boolean;
               pragma Unreferenced (Ignore_B);
            begin
               if not Selection.Ready then
                  Rep.tag := (label => FPP.Reply_Pick_Cancelled, length => 0,
                              protocol => 0, ipc => <>, reserved => 0);
                  Sent := IPC.Answer_Current (Who, Rep);
               else
                  Pol_Req :=
                    (Source_Domain       => Selection.Source_Domain,
                     Source_Rank         => Selection.Source_Rank,
                     Source_Frozen       => Selection.Source_Frozen,
                     Dest_Domain         => Caller_Dom,
                     Dest_Rank           => Selection.Dest_Rank,
                     Dest_Frozen         => Selection.Dest_Frozen,
                     User_Confirmed      => Selection.Confirmed,
                     Guard_Approved      => Selection.Guard_Approved,
                     Request_Write       => Req_Write,
                     Source_Allows_Read  => True,
                     Source_Allows_Write => True);
                  Decision := FP.Evaluate_Pick (Pol_Req);

                  case Decision is
                     when FP.Allow_Cross_Domain_RO_Snapshot =>
                        Build_File_Snapshot
                          (Selection.Path (1 .. Selection.Path_Len),
                           Snap_Mem, Snap_Size, Snap_OK);
                        Selection := (others => <>);
                        if Snap_OK then
                           Rep.tag := (label => FPP.Reply_Pick_Snapshot, length => 2,
                                       protocol => 0, ipc => <>, reserved => 0);
                           Rep.words := [0 => Snap_Size, 1 => 0, 2 => 0, 3 => 0];
                           declare
                              R_Res : constant IPC.Reply_Result :=
                                IPC.Reply_With
                                  (Who, Rep,
                                   [1 => IPC.Copied (MO.Copy (Snap_Mem, Read_Only_No_Grant))]);
                              pragma Unreferenced (R_Res);
                           begin
                              null;
                           end;
                           Ignore_B := MO.Close (Snap_Mem);
                        else
                           Rep.tag := (label => FPP.Reply_Pick_Error, length => 0,
                                       protocol => 0, ipc => <>, reserved => 0);
                           Sent := IPC.Answer_Current (Who, Rep);
                        end if;

                     when FP.Allow_Same_Domain_RO | FP.Allow_Same_Domain_RW =>
                        declare
                           Path_Copy : constant String :=
                             Selection.Path (1 .. Selection.Path_Len);
                           Is_RW     : constant Boolean :=
                             Decision = FP.Allow_Same_Domain_RW;
                           Loan      : MO.Memory := MO.No_Memory;
                           Out_Addr  : System.Address;
                           Mapped    : Unsigned_64;
                           Got_Out   : Boolean := False;
                        begin
                           Selection := (others => <>);
                           if IPC.Offers (Req) then
                              CuBit.Memory_Loans.Map_Offered
                                (Who, Unsigned_64 (Path_Copy'Length), Writable => True,
                                 Mem => Loan, Base => Out_Addr,
                                 Mapped_Bytes => Mapped, OK => Got_Out);
                              if Got_Out then
                                 declare
                                    Dst : String (1 .. Path_Copy'Length)
                                      with Import, Address => Out_Addr;
                                 begin
                                    Dst := Path_Copy;
                                 end;
                                 CuBit.Memory_Loans.Close_Mapped (Loan);
                              end if;
                           end if;
                           Rep.tag := (label => FPP.Reply_Pick_Path, length => 2,
                                       protocol => 0, ipc => <>, reserved => 0);
                           Rep.words :=
                             [0 => Unsigned_64 (Path_Copy'Length),
                              1 => (if Is_RW then 1 else 0), 2 => 0, 3 => 0];
                           Sent := IPC.Answer_Current (Who, Rep);
                        end;

                     when FP.Refuse_Unconfirmed =>
                        Selection := (others => <>);
                        Rep.tag := (label => FPP.Reply_Pick_Cancelled, length => 0,
                                    protocol => 0, ipc => <>, reserved => 0);
                        Sent := IPC.Answer_Current (Who, Rep);

                     when others =>
                        Selection := (others => <>);
                        Rep.tag := (label => FPP.Reply_Pick_Denied, length => 1,
                                    protocol => 0, ipc => <>, reserved => 0);
                        Rep.words := [0 => Unsigned_64 (FP.Pick_Outcome'Pos (Decision)),
                                      others => 0];
                        Sent := IPC.Answer_Current (Who, Rep);
                  end case;
               end if;
            end;

         when others =>
            Rep.tag := (label => FPP.Reply_Pick_Error, length => 0,
                        protocol => 0, ipc => <>, reserved => 0);
            Sent := IPC.Answer_Current (Who, Rep);
      end case;

      <<Continue_Loop>>
   end loop;
end Main;
