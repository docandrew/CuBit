------------------------------------------------------------------------------
--  CuBit Broker File Picker ("Powerbox", CTX-001 Slice 4 + Standalone GUI)
--
--  Runs in System_Domain as a kernel Broker_Endpoint. Mediates file/folder
--  open/share requests from any Trust Domain without ever giving the caller
--  directory browsing authority outside its Domain_Ceiling.
--
--  All handoff decisions pass through the SPARK level-2 proved
--  File_Picker_Policy.Evaluate_Pick:
--    * Same-domain pick  -> Reply_Pick_Path / Reply_Pick_Paths
--    * Cross-domain pick -> Reply_Pick_Snapshot (immutable Read-Only CAP_MEMORY
--                           snapshot of the one chosen file; NO Grant, NO Write,
--                           NO directory visibility)
--    * High -> Low without Guard, frozen domain, or unconfirmed -> Reply_Pick_Denied
--
--  In desktop sessions (Startup.Desktop.Present), interactive Op_Pick_Open
--  requests open a dedicated standalone OS window via File_Picker_UI so small
--  caller windows (e.g. CuBit Amp Mini Mode) never resize or draw overlays.
--  In headless KVM probes (domain-slice4-probe), Startup.Desktop is absent
--  and Op_Pick_Headless_Select drives deterministic policy tests.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with System.Storage_Elements; use System.Storage_Elements;

with Domain_Control_ABI;
with Domain_Identities;
with Memory_Object_ABI;
with CuBit.File_Picker_Codec;
with CuBit.File_Picker_Protocol;
with CuBit.Filesystems;
with CuBit.Filesystem.Client;
with CuBit.Foundation;
with CuBit.Foundation.Runtime;
with CuBit.Foundation.Service;
with CuBit.Handles; use CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Launch_Block;
pragma Unreferenced (CuBit.Launch_Block);
with CuBit.Memory_Loans;
with CuBit.Messages;
with File_Picker_Policy;
with File_Picker_UI;
with Startup;

procedure Main is
   package DCA renames Domain_Control_ABI;
   package DI  renames Domain_Identities;
   package FP  renames File_Picker_Policy;
   package FPC renames CuBit.File_Picker_Codec;
   package FPP renames CuBit.File_Picker_Protocol;
   package FS  renames CuBit.Filesystems;
   package FSC renames CuBit.Filesystem.Client;
   package IPC renames CuBit.Handles.IPC;
   package MO  renames CuBit.Handles.Memory_Objects;
   package M   renames CuBit.Messages;

   use type DI.Domain_Identity;
   use type FP.Pick_Outcome;
   use type FPP.Pick_Flags;
   use type FS.File_Handle;
   use type File_Picker_UI.UI_Result_Kind;
   use type Memory_Object_ABI.Outcome;

   Read_Only_No_Grant : constant Rights :=
     (Read => True, others => False);

   --  Optional wired endpoints (slot 1 = Filesystem, slot 2 = Procmgr/TrustMap).
   Cmd_Bind_Endpoint : constant Unsigned_32 := 16#D30E#;
   FS_Ep             : Endpoint := No_Endpoint;
   Procmgr_Ep        : Endpoint := No_Endpoint;

   --  Pending user selection (populated by System-domain Op_Pick_Headless_Select
   --  for automated live KVM testing).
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

   --  Reusable 2-page IO loan buffer for filesystem snapshot reads.
   IO_Buf    : CuBit.Memory_Loans.Buffer;
   IO_Buf_OK : Boolean := False;

   --  Read file at Path from FS_Ep into a newly created CAP_MEMORY object
   --  suitable for deriving a Read-Only immutable snapshot to the caller.
   procedure Build_File_Snapshot
     (Path       : String;
      Mem_Out    : out MO.Memory;
      Size_Out   : out Unsigned_64;
      OK         : out Boolean)
   is
      Open_Rep      : FS.Open_Reply;
      FS_Outcome    : FSC.Outcome_Kind;
      Close_Outcome : FSC.Outcome_Kind;
      pragma Warnings (Off, Close_Outcome);
      Handle        : FS.File_Handle := 0;
      File_Size     : Unsigned_64 := 0;
      Pages         : Unsigned_64 := 1;
      Map_Addr      : System.Address := System.Null_Address;
      Offset        : Unsigned_64 := 0;
      Chunk_Max     : constant Unsigned_64 := 8_192;
      Ignore_B      : Boolean;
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

      FSC.Open_File
        (Target      => FS_Ep,
         Path        => Path,
         Options     => FS.OPEN_READ_ONLY,
         Loan        => IO_Buf,
         Reply       => Open_Rep,
         Outcome     => FS_Outcome,
         Deadline_Ms => 3_000);
      if not FSC.Succeeded (FS_Outcome) then
         return;
      end if;

      Handle := Open_Rep.Handle;
      File_Size := Open_Rep.Size_Bytes;
      if Handle = 0 or else File_Size > FPP.Max_Snapshot_Bytes then
         if Handle /= 0 then
            FSC.Close_File (FS_Ep, Handle, Close_Outcome, Deadline_Ms => 2_000);
         end if;
         return;
      end if;

      Pages := (if File_Size = 0 then 1 else (File_Size + 4_095) / 4_096);
      if MO.Create (MO.Own_Process, Memory_Object_ABI.Page_Count (Pages),
                    Writable => True, Item => Mem_Out, Grant => True) /= Memory_Object_ABI.Done
      then
         FSC.Close_File (FS_Ep, Handle, Close_Outcome, Deadline_Ms => 2_000);
         return;
      end if;
      if MO.Map (Mem_Out, Writable => True, Address => Map_Addr) /= Memory_Object_ABI.Done then
         Ignore_B := MO.Close (Mem_Out);
         Mem_Out := MO.No_Memory;
         FSC.Close_File (FS_Ep, Handle, Close_Outcome, Deadline_Ms => 2_000);
         return;
      end if;

      while Offset < File_Size loop
         declare
            Want : constant Unsigned_64 := Unsigned_64'Min (Chunk_Max, File_Size - Offset);
            Got  : Unsigned_64 := 0;
         begin
            FSC.Read_At
              (Target      => FS_Ep,
               Handle      => Handle,
               Offset      => Offset,
               Count       => Want,
               Loan        => IO_Buf,
               Bytes_Read  => Got,
               Outcome     => FS_Outcome,
               Deadline_Ms => 3_000);
            if not FSC.Succeeded (FS_Outcome) then
               declare
                  Ignore_U : constant Memory_Object_ABI.Outcome := MO.Unmap (Mem_Out);
                  pragma Unreferenced (Ignore_U);
               begin
                  null;
               end;
               Ignore_B := MO.Close (Mem_Out);
               Mem_Out := MO.No_Memory;
               FSC.Close_File (FS_Ep, Handle, Close_Outcome, Deadline_Ms => 2_000);
               return;
            end if;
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

      FSC.Close_File (FS_Ep, Handle, Close_Outcome, Deadline_Ms => 2_000);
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

   procedure Init_File_Picker (OK : out Boolean) is
      Reg_OK : Boolean := True;
   begin
      if Startup.Logstore.Present then
         CuBit.Foundation.Runtime.Route_Logstore;
      end if;

      CuBit.Memory_Loans.Create_Mapped (2, IO_Buf, IO_Buf_OK);
      if not IO_Buf_OK then
         OK := False;
         return;
      end if;

      if Startup.Filesystem.Present and then not Valid (FS_Ep) then
         FS_Ep := Startup.Filesystem.Value;
         File_Picker_UI.Bind_Filesystem (FS_Ep);
      end if;

      if Startup.Registration.Present then
         CuBit.Foundation.Runtime.Register_Service
           (CuBit.Foundation.Role_ID (FPP.Service_Role),
            Startup.Registration.Value,
            Reg_OK);
         if Reg_OK and then Startup.Logstore.Present then
            M.debugPrint
              ("file-picker: ready (role 53, gui="
               & (if Startup.Desktop.Present then "standalone" else "headless")
               & ")" & ASCII.LF);
         end if;
      end if;

      OK := Reg_OK;
   end Init_File_Picker;

   procedure Handle_Interactive_Pick
     (From       : M.Process_ID;
      Request    : M.Message;
      Caller_Dom : DI.Domain_Identity;
      Flags      : FPP.Pick_Flags)
   is
      Saved       : constant IPC.Saved_Reply := IPC.Save_Reply;
      Rep         : M.Message := M.NULL_MESSAGE;
      Loan        : MO.Memory := MO.No_Memory;
      Loan_Addr   : System.Address := System.Null_Address;
      Loan_Bytes  : Unsigned_64 := 0;
      Got_Loan    : Boolean := False;
      Desc        : FPC.Pick_Descriptor := FPC.Empty_Descriptor;
      Desc_Valid  : Boolean := False;
      UI_Kind     : File_Picker_UI.UI_Result_Kind := File_Picker_UI.Result_Cancelled;
      Picked_Path : String (1 .. FPP.Max_Path_Bytes) := [others => ' '];
      Picked_Len  : Natural := 0;
      Multi_Count : Natural := 0;
      Req_Write   : constant Boolean := (Flags and FPP.Pick_Request_Write) /= 0;
      Want_Snap   : constant Boolean := (Flags and FPP.Pick_Want_Snapshot) /= 0;
      Pol_Req     : FP.Pick_Request;
      Decision    : FP.Pick_Outcome;
      Sent        : Boolean;
      pragma Unreferenced (Sent);
   begin
      if not Saved.Saved then
         Rep.tag := (label => FPP.Reply_Pick_Error, length => 0,
                     protocol => 0, ipc => <>, reserved => 0);
         Sent := IPC.Answer_Current (From, Rep);
         return;
      end if;

      if IPC.Offers (Request) then
         CuBit.Memory_Loans.Map_Offered
           (From, FPP.Loan_Bytes, Writable => True,
            Mem => Loan, Base => Loan_Addr, Mapped_Bytes => Loan_Bytes, OK => Got_Loan);
      end if;

      if Got_Loan and then Request.words (1) >= 8
        and then Request.words (1) <= Loan_Bytes
      then
         declare
            Cap : constant Positive :=
              Positive (Unsigned_64'Min (Loan_Bytes, Unsigned_64 (FPP.Interactive_Loan_Bytes)));
            Req_Len : constant Natural :=
              Natural (Unsigned_64'Min (Request.words (1), Unsigned_64 (Cap)));
            Buf : constant FPC.Byte_Buffer (1 .. Cap)
              with Import, Address => Loan_Addr;
         begin
            FPC.Decode_Request (Buf, Req_Len, Desc, Desc_Valid);
            if not Desc_Valid then
               Desc := FPC.Empty_Descriptor;
            end if;
         end;
      end if;

      File_Picker_UI.Show_And_Wait
        (Active_Caller => From,
         Flags         => Flags,
         Desc          => Desc,
         Kind          => UI_Kind,
         Path          => Picked_Path,
         Path_Len      => Picked_Len,
         Multi_Count   => Multi_Count);

      if UI_Kind = File_Picker_UI.Result_Error then
         Rep.tag := (label => FPP.Reply_Pick_Error, length => 0,
                     protocol => 0, ipc => <>, reserved => 0);
         Sent := IPC.Answer (Saved.Handle, Rep);
         if Got_Loan then
            CuBit.Memory_Loans.Close_Mapped (Loan);
         end if;
         return;
      end if;

      Pol_Req :=
        (Source_Domain       => Caller_Dom,
         Source_Rank         => FP.Unranked_Peer,
         Source_Frozen       => False,
         Dest_Domain         => Caller_Dom,
         Dest_Rank           => FP.Unranked_Peer,
         Dest_Frozen         => False,
         User_Confirmed      =>
           UI_Kind in File_Picker_UI.Result_Single_File
                    | File_Picker_UI.Result_Multi_Files
                    | File_Picker_UI.Result_Folder,
         Guard_Approved      => False,
         Request_Write       => Req_Write,
         Source_Allows_Read  => True,
         Source_Allows_Write => True);
      Decision := FP.Evaluate_Pick (Pol_Req);

      case Decision is
         when FP.Refuse_Unconfirmed =>
            Rep.tag := (label => FPP.Reply_Pick_Cancelled, length => 0,
                        protocol => 0, ipc => <>, reserved => 0);
            Sent := IPC.Answer (Saved.Handle, Rep);

         when FP.Allow_Cross_Domain_RO_Snapshot =>
            if UI_Kind = File_Picker_UI.Result_Single_File and then Picked_Len > 0 then
               declare
                  Snap_Mem  : MO.Memory := MO.No_Memory;
                  Snap_Size : Unsigned_64 := 0;
                  Snap_OK   : Boolean := False;
                  Ignore_B  : Boolean;
                  pragma Unreferenced (Ignore_B);
               begin
                  Build_File_Snapshot
                    (Picked_Path (1 .. Picked_Len), Snap_Mem, Snap_Size, Snap_OK);
                  if Snap_OK then
                     if Got_Loan and then Unsigned_64 (Picked_Len) <= Loan_Bytes then
                        declare
                           Dst : String (1 .. Picked_Len) with Import, Address => Loan_Addr;
                        begin
                           Dst := Picked_Path (1 .. Picked_Len);
                        end;
                     end if;
                     Rep.tag := (label => FPP.Reply_Pick_Snapshot, length => 2,
                                 protocol => 0, ipc => <>, reserved => 0);
                     Rep.words :=
                       [0 => Snap_Size,
                        1 => (if Got_Loan then Unsigned_64 (Picked_Len) else 0),
                        2 => 0, 3 => 0];
                     declare
                        R_Res : constant IPC.Reply_Result :=
                          IPC.Reply_Saved_With
                            (Saved.Handle, Rep,
                             [1 => IPC.Copied (MO.Copy (Snap_Mem, Read_Only_No_Grant))]);
                        pragma Unreferenced (R_Res);
                     begin
                        null;
                     end;
                     Ignore_B := MO.Close (Snap_Mem);
                  else
                     Rep.tag := (label => FPP.Reply_Pick_Error, length => 0,
                                 protocol => 0, ipc => <>, reserved => 0);
                     Sent := IPC.Answer (Saved.Handle, Rep);
                  end if;
               end;
            else
               Rep.tag := (label => FPP.Reply_Pick_Denied, length => 1,
                           protocol => 0, ipc => <>, reserved => 0);
               Rep.words := [0 => Unsigned_64 (FP.Pick_Outcome'Pos (Decision)), others => 0];
               Sent := IPC.Answer (Saved.Handle, Rep);
            end if;

         when FP.Allow_Same_Domain_RO | FP.Allow_Same_Domain_RW =>
            if Want_Snap and then UI_Kind = File_Picker_UI.Result_Single_File
              and then Picked_Len > 0
            then
               declare
                  Snap_Mem  : MO.Memory := MO.No_Memory;
                  Snap_Size : Unsigned_64 := 0;
                  Snap_OK   : Boolean := False;
                  Ignore_B  : Boolean;
                  pragma Unreferenced (Ignore_B);
               begin
                  Build_File_Snapshot
                    (Picked_Path (1 .. Picked_Len), Snap_Mem, Snap_Size, Snap_OK);
                  if Snap_OK then
                     if Got_Loan and then Unsigned_64 (Picked_Len) <= Loan_Bytes then
                        declare
                           Dst : String (1 .. Picked_Len) with Import, Address => Loan_Addr;
                        begin
                           Dst := Picked_Path (1 .. Picked_Len);
                        end;
                     end if;
                     Rep.tag := (label => FPP.Reply_Pick_Snapshot, length => 2,
                                 protocol => 0, ipc => <>, reserved => 0);
                     Rep.words :=
                       [0 => Snap_Size,
                        1 => (if Got_Loan then Unsigned_64 (Picked_Len) else 0),
                        2 => 0, 3 => 0];
                     declare
                        R_Res : constant IPC.Reply_Result :=
                          IPC.Reply_Saved_With
                            (Saved.Handle, Rep,
                             [1 => IPC.Copied (MO.Copy (Snap_Mem, Read_Only_No_Grant))]);
                        pragma Unreferenced (R_Res);
                     begin
                        null;
                     end;
                     Ignore_B := MO.Close (Snap_Mem);
                  else
                     Rep.tag := (label => FPP.Reply_Pick_Error, length => 0,
                                 protocol => 0, ipc => <>, reserved => 0);
                     Sent := IPC.Answer (Saved.Handle, Rep);
                  end if;
               end;
            elsif UI_Kind = File_Picker_UI.Result_Multi_Files
              and then Multi_Count > 0 and then Got_Loan
            then
               declare
                  Cap   : constant Positive :=
                    Positive (Unsigned_64'Min (Loan_Bytes, Unsigned_64 (FPP.Interactive_Loan_Bytes)));
                  Buf   : FPC.Byte_Buffer (1 .. Cap) with Import, Address => Loan_Addr;
                  Used  : Natural := 0;
                  Count : Natural := 0;
                  OK_M  : Boolean := False;
                  OK_A  : Boolean := False;
               begin
                  FPC.Begin_Multi_Paths (Buf, File_Picker_UI.Multi_Dir, Used, Count, OK_M);
                  if OK_M then
                     for I in 1 .. Multi_Count loop
                        declare
                           Nm : constant String := File_Picker_UI.Multi_File_Name (I);
                        begin
                           if Nm'Length in 1 .. FPP.Max_Name_Bytes then
                              FPC.Append_Multi_Path (Buf, Used, Count, Nm, OK_A);
                              exit when not OK_A;
                           end if;
                        end;
                     end loop;
                  end if;
                  if OK_M and then Count > 0 then
                     Rep.tag := (label => FPP.Reply_Pick_Paths, length => 2,
                                 protocol => 0, ipc => <>, reserved => 0);
                     Rep.words := [0 => Unsigned_64 (Used), 1 => Unsigned_64 (Count), 2 => 0, 3 => 0];
                  else
                     Rep.tag := (label => FPP.Reply_Pick_Error, length => 0,
                                 protocol => 0, ipc => <>, reserved => 0);
                  end if;
                  Sent := IPC.Answer (Saved.Handle, Rep);
               end;
            elsif Picked_Len > 0 then
               declare
                  Is_RW : constant Boolean := Decision = FP.Allow_Same_Domain_RW;
                  Is_F  : constant Boolean := UI_Kind = File_Picker_UI.Result_Folder;
                  R_Flg : constant Unsigned_64 :=
                    (if Is_RW then FPP.Result_Flag_RW else 0)
                    or (if Is_F then FPP.Result_Flag_Folder else 0);
               begin
                  if Got_Loan and then Unsigned_64 (Picked_Len) <= Loan_Bytes then
                     declare
                        Dst : String (1 .. Picked_Len) with Import, Address => Loan_Addr;
                     begin
                        Dst := Picked_Path (1 .. Picked_Len);
                     end;
                  end if;
                  Rep.tag := (label => FPP.Reply_Pick_Path, length => 2,
                              protocol => 0, ipc => <>, reserved => 0);
                  Rep.words := [0 => Unsigned_64 (Picked_Len), 1 => R_Flg, 2 => 0, 3 => 0];
                  Sent := IPC.Answer (Saved.Handle, Rep);
               end;
            else
               Rep.tag := (label => FPP.Reply_Pick_Error, length => 0,
                           protocol => 0, ipc => <>, reserved => 0);
               Sent := IPC.Answer (Saved.Handle, Rep);
            end if;

         when others =>
            Rep.tag := (label => FPP.Reply_Pick_Denied, length => 1,
                        protocol => 0, ipc => <>, reserved => 0);
            Rep.words := [0 => Unsigned_64 (FP.Pick_Outcome'Pos (Decision)), others => 0];
            Sent := IPC.Answer (Saved.Handle, Rep);
      end case;

      if Got_Loan then
         CuBit.Memory_Loans.Close_Mapped (Loan);
      end if;
   end Handle_Interactive_Pick;

   procedure Handle_File_Picker_Request
     (From    : M.Process_ID;
      Request : M.Message;
      Done    : in out Boolean)
   is
      pragma Unreferenced (Done);
      Rep  : M.Message := M.NULL_MESSAGE;
      Sent : Boolean;
      pragma Unreferenced (Sent);
   begin
      case Request.tag.label is
         --  System-domain wiring: bind Filesystem (1) or Procmgr (2) endpoint.
         when Cmd_Bind_Endpoint =>
            declare
               Is_Sys       : constant Boolean :=
                 Request.senderDomain = DI.No_Domain
                 or else Request.senderDomain = DI.System_Domain;
               Slot         : constant Unsigned_64 := Request.words (0);
               Got          : IPC.Received_Handles;
               Acc          : IPC.Accepted_Endpoint;
               Ignore_Close : IPC.Close_Result;
               pragma Unreferenced (Ignore_Close);
            begin
               Rep.tag := (label => DCA.Reply_Broker_Denied, length => 0,
                           protocol => 0, ipc => <>, reserved => 0);
               if Is_Sys then
                  Got := IPC.Take_Offered (From, 1);
                  if Got.Count = 1 then
                     Acc := IPC.Accept_Endpoint (IPC.Carried_At (Got, 1));
                     if Acc.OK then
                        if Slot = 1 then
                           if Valid (FS_Ep) then
                              Ignore_Close := IPC.Close (FS_Ep);
                           end if;
                           FS_Ep := Acc.Value;
                           File_Picker_UI.Bind_Filesystem (FS_Ep);
                           Rep.tag.label := DCA.Reply_Broker_OK;
                        elsif Slot = 2 then
                           if Valid (Procmgr_Ep) then
                              Ignore_Close := IPC.Close (Procmgr_Ep);
                           end if;
                           Procmgr_Ep := Acc.Value;
                           Rep.tag.label := DCA.Reply_Broker_OK;
                        else
                           Ignore_Close := IPC.Close (Acc.Value);
                        end if;
                     else
                        Ignore_Close := IPC.Close (IPC.Carried_At (Got, 1));
                     end if;
                  end if;
               end if;
               Sent := IPC.Answer_Current (From, Rep);
            end;

         --  Cancel when idle is a clean no-op.
         when FPP.Op_Pick_Cancel =>
            Rep.tag := (label => FPP.Reply_Pick_Cancelled, length => 0,
                        protocol => 0, ipc => <>, reserved => 0);
            Sent := IPC.Answer_Current (From, Rep);

         --  System-domain automated test selection hook (CTX-001 Slice 4).
         when FPP.Op_Pick_Headless_Select =>
            declare
               Is_Sys : constant Boolean :=
                 Request.senderDomain = DI.No_Domain
                 or else Request.senderDomain = DI.System_Domain;
               P_Len  : constant Unsigned_64 := Request.words (1);
               Flags  : constant Unsigned_64 := Request.words (2);
               Ranks  : constant Unsigned_64 := Request.words (3);
               Loan   : MO.Memory := MO.No_Memory;
               Addr   : System.Address;
               Mapped : Unsigned_64;
               Got_M  : Boolean := False;
            begin
               Rep.tag := (label => DCA.Reply_Broker_Denied, length => 0,
                           protocol => 0, ipc => <>, reserved => 0);
               if Is_Sys and then P_Len in 1 .. FPP.Max_Path_Bytes then
                  CuBit.Memory_Loans.Map_Offered
                    (From, P_Len, Writable => False, Mem => Loan, Base => Addr,
                     Mapped_Bytes => Mapped, OK => Got_M);
                  if Got_M then
                     declare
                        Src : String (1 .. Natural (P_Len)) with Import, Address => Addr;
                     begin
                        Selection := (others => <>);
                        Selection.Ready := True;
                        Selection.Source_Domain := DI.From_Word (Request.words (0));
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
               Sent := IPC.Answer_Current (From, Rep);
            end;

         --  Client pick request from ANY Trust Domain.
         when FPP.Op_Pick_Open =>
            declare
               Caller_Dom : constant DI.Domain_Identity :=
                 (if Request.senderDomain = DI.No_Domain then DI.System_Domain
                  else Request.senderDomain);
               Flags      : constant FPP.Pick_Flags := FPP.Pick_Flags (Request.words (0));
               Req_Write  : constant Boolean := (Flags and FPP.Pick_Request_Write) /= 0;
               Pol_Req    : FP.Pick_Request;
               Decision   : FP.Pick_Outcome;
               Snap_Mem   : MO.Memory := MO.No_Memory;
               Snap_Size  : Unsigned_64 := 0;
               Snap_OK    : Boolean := False;
               Ignore_B   : Boolean;
               pragma Unreferenced (Ignore_B);
            begin
               if not Selection.Ready
                 and then (Flags and FPP.Pick_Interactive) /= 0
                 and then Startup.Desktop.Present
               then
                  Handle_Interactive_Pick (From, Request, Caller_Dom, Flags);
                  return;
               end if;

               if not Selection.Ready then
                  Rep.tag := (label => FPP.Reply_Pick_Cancelled, length => 0,
                              protocol => 0, ipc => <>, reserved => 0);
                  Sent := IPC.Answer_Current (From, Rep);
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
                                  (From, Rep,
                                   [1 => IPC.Copied (MO.Copy (Snap_Mem, Read_Only_No_Grant))]);
                              pragma Unreferenced (R_Res);
                           begin
                              null;
                           end;
                           Ignore_B := MO.Close (Snap_Mem);
                        else
                           Rep.tag := (label => FPP.Reply_Pick_Error, length => 0,
                                       protocol => 0, ipc => <>, reserved => 0);
                           Sent := IPC.Answer_Current (From, Rep);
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
                           if IPC.Offers (Request) then
                              CuBit.Memory_Loans.Map_Offered
                                (From, Unsigned_64 (Path_Copy'Length), Writable => True,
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
                           Sent := IPC.Answer_Current (From, Rep);
                        end;

                     when FP.Refuse_Unconfirmed =>
                        Selection := (others => <>);
                        Rep.tag := (label => FPP.Reply_Pick_Cancelled, length => 0,
                                    protocol => 0, ipc => <>, reserved => 0);
                        Sent := IPC.Answer_Current (From, Rep);

                     when others =>
                        Selection := (others => <>);
                        Rep.tag := (label => FPP.Reply_Pick_Denied, length => 1,
                                    protocol => 0, ipc => <>, reserved => 0);
                        Rep.words := [0 => Unsigned_64 (FP.Pick_Outcome'Pos (Decision)),
                                      others => 0];
                        Sent := IPC.Answer_Current (From, Rep);
                  end case;
               end if;
            end;

         when others =>
            Rep.tag := (label => FPP.Reply_Pick_Error, length => 0,
                        protocol => 0, ipc => <>, reserved => 0);
            Sent := IPC.Answer_Current (From, Rep);
      end case;
   end Handle_File_Picker_Request;

   procedure Quiesce_File_Picker is
      Ignore_Close : IPC.Close_Result;
      pragma Unreferenced (Ignore_Close);
   begin
      File_Picker_UI.Shutdown;
      Selection := (others => <>);
      if IO_Buf_OK then
         CuBit.Memory_Loans.Close (IO_Buf);
         IO_Buf_OK := False;
      end if;
      if Valid (FS_Ep) then
         Ignore_Close := IPC.Close (FS_Ep);
         FS_Ep := No_Endpoint;
      end if;
      if Valid (Procmgr_Ep) then
         Ignore_Close := IPC.Close (Procmgr_Ep);
         Procmgr_Ep := No_Endpoint;
      end if;
   end Quiesce_File_Picker;

   package File_Picker_Service is new CuBit.Foundation.Service
     (Service_Role              => CuBit.Foundation.No_Role,
      Max_Carried_Handles       => 4,
      Route_Console_To_Logstore => False,
      Init                      => Init_File_Picker,
      Handle_Request            => Handle_File_Picker_Request,
      Quiesce                   => Quiesce_File_Picker);
begin
   File_Picker_Service.Run;
end Main;
