------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Implementation of stateful filesystem.svc hot-swap handoff (HOTSWAP-001.3)
--  and live block-driver endpoint rebinding.
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Unchecked_Deallocation;
with Memory_Object_ABI;
with SPARKNaCl;
with SPARKTLSCrypto.Hashing.SHA384;
with CuBit.Console_Route;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Monotonic;
with Domain_Identities;
with Fs_Attachments;
with Fs_Volumes;
with Service_Handoff_ABI;
with FS_Handoff_ABI;
with Fs_Server.Delegations;
with Fs_Server.Handles;
with Fs_Server.Locks;
with Fs_Server.Replies;
with Fs_Server.Storage;
with Fs_Server.Watches;

package body Fs_Server.Handoff is

   use ASCII;
   package SHA renames Service_Handoff_ABI;
   package FHA renames FS_Handoff_ABI;
   package MO renames CuBit.Handles.Memory_Objects;
   package IPC renames CuBit.Handles.IPC;

   use type SHA.Handoff_Phase, SHA.Decode_Status;
   use type Memory_Object_ABI.Outcome;
   use type IPC.Reply_Outcome;

   Page_Bytes : constant := 4096;

   Phase           : SHA.Handoff_Phase := SHA.Phase_Running;
   Exit_Requested  : Boolean := False;
   Standby_Capsule : MO.Memory := MO.No_Memory;

   --  Attached block & backend endpoints mapped 1..Exported_Endpoint_Count during export.
   Exported_Endpoints      : array (1 .. FHA.Max_Exported_Endpoints) of CuBit.Handles.Endpoint :=
     [others => CuBit.Handles.No_Endpoint];
   Exported_Endpoint_Count : Natural range 0 .. FHA.Max_Exported_Endpoints := 0;

   --  Endpoints staged into a successor prior to Op_Handoff_Adopt.
   Adopted_Endpoints : array (1 .. FHA.Max_Exported_Endpoints) of CuBit.Handles.Endpoint :=
     [others => CuBit.Handles.No_Endpoint];

   function isQuiesced return Boolean is
     (not SHA.Admits_Mutations (Phase));

   function shouldExitAfterCommit return Boolean is
     (Exit_Requested);

   function isProcmgrSystem (sender : Process_ID; msg : Message) return Boolean is
     (sender /= No_Process
      and then sender = Registered_Driver (DRIVER_PROCMGR)
      and then msg.senderDomain = Domain_Identities.System_Domain);

   function Align8 (N : Natural) return Natural is
     (((N + 7) / 8) * 8);

   --  Compute FIPS 180-4 SHA-384 over bytes 0 .. Total_Bytes - 1 of a capsule
   --  with header digest bytes [64 .. 111] zeroed.
   procedure Compute_Capsule_Digest
     (Base        : System.Address;
      Total_Bytes : Natural;
      Digest      : out SHA.Digest_Bytes)
   is
      Raw : SHA.Byte_Buffer (0 .. Total_Bytes - 1)
        with Import, Address => Base;
      --  Hash via SPARKTLSCrypto.Hashing.SHA384 over a heap-backed canonical
      --  copy with digest slot zeroed so read-only mappings work seamlessly.
      type Byte_Seq_Access is access SPARKNaCl.Byte_Seq;
      procedure Free_Bytes is new Ada.Unchecked_Deallocation
        (SPARKNaCl.Byte_Seq, Byte_Seq_Access);
      Copy : Byte_Seq_Access := new SPARKNaCl.Byte_Seq (0 .. SPARKNaCl.N32 (Total_Bytes - 1));
      Out_Dig : SPARKTLSCrypto.Hashing.SHA384.Digest;
   begin
      for I in 0 .. Total_Bytes - 1 loop
         if I in SHA.Digest_Field_Offset .. SHA.Digest_Field_End then
            Copy (SPARKNaCl.N32 (I)) := 0;
         else
            Copy (SPARKNaCl.N32 (I)) := SPARKNaCl.Byte (Raw (I));
         end if;
      end loop;
      SPARKTLSCrypto.Hashing.SHA384.Hash (Out_Dig, Copy.all);
      Free_Bytes (Copy);
      for I in SHA.Digest_Index loop
         Digest (I) := Unsigned_8 (Out_Dig (SPARKNaCl.N32 (I)));
      end loop;
   end Compute_Capsule_Digest;

   procedure Close_Standby_Capsule (Revoke_Object : Boolean := True) is
      Ignore_Rev : Memory_Object_ABI.Outcome;
      Ignore_Cls : Boolean;
   begin
      if MO.Valid (Standby_Capsule) then
         if Revoke_Object then
            Ignore_Rev := MO.Revoke (Standby_Capsule);
         end if;
         Ignore_Cls := MO.Close (Standby_Capsule);
         Standby_Capsule := MO.No_Memory;
      end if;
      Exported_Endpoints := [others => CuBit.Handles.No_Endpoint];
      Exported_Endpoint_Count := 0;
   end Close_Standby_Capsule;

   procedure handleHandoffExport (sender : Process_ID; msg : Message) is
      OK : Boolean;
      Active_Handles  : Natural := 0;
      Gone_Count      : Natural := 0;
      Orph_Count      : Natural := 0;
      Lock_Items      : FHA.Lock_Record_Array (1 .. FHA.Max_Locks);
      Lock_Count      : Natural := 0;
      Vol_Count       : constant Natural := Natural (Volume_List.Count (Volumes));
      Vol_Ep_Slot     : array (Volume_Index) of Unsigned_16 := [others => 0];
      Backend_Ep_Slot : array (Fs_Volumes.Backend_Slot) of Unsigned_16 := [others => 0];
   begin
      if not isProcmgrSystem (sender, msg) then
         Replies.sendReply (sender, REPLY_ACCESS_DENIED, 0);
         return;
      end if;

      SHA.Enter_Quiesced_Standby (Phase, OK);
      if not OK then
         Replies.sendReply (sender, REPLY_BUSY, 0);
         return;
      end if;

      --  1. Recall write delegations & harvest dirty client pages, settle watches,
      --     and flush every admitted writable volume cleanly to disk (keep mounts
      --     alive so Op_Handoff_Resume rollback is instant).
      for q in clientQueues'Range loop
         if clientQueues (q).owner /= No_Process then
            Delegations.recallOwner (q);
         end if;
      end loop;
      for slot in files'Range loop
         if files (slot).active and then files (slot).objectKind = FILE_OBJECT then
            Watches.reportModified (slot);
         end if;
      end loop;
      Watches.settleWatches;

      for V in 1 .. Volume_List.Count (Volumes) loop
         if Contexts (V).Status = Admitted then
            declare
               Stat       : VBP.Volume_Stat_Record;
               Stat_Label : Unsigned_32;
               Dirty      : Boolean;
               Flush_Lbl  : Unsigned_32;
            begin
               Fs_Volumes.Stat_Volume (Contexts (V).Fs, Stat, Stat_Label);
               if Stat_Label /= REPLY_OK then
                  debugPrint ("FS Handoff: stat failed on volume " &
                              Volume_List.Name (Volumes, V) & "; aborting export" & LF);
                  SHA.Resume_From_Standby (Phase, OK);
                  Replies.sendReply (sender, REPLY_IO_ERROR, 0);
                  return;
               end if;
               if Stat.Dirty_Flag /= 0 then
                  Fs_Volumes.Flush_Volume (Contexts (V).Fs, VBP.Flush_Sync, Dirty, Flush_Lbl);
                  if Flush_Lbl /= REPLY_OK then
                     debugPrint ("FS Handoff: flush failed on volume " &
                                 Volume_List.Name (Volumes, V) & "; aborting export" & LF);
                     SHA.Resume_From_Standby (Phase, OK);
                     Replies.sendReply (sender, REPLY_IO_ERROR, 0);
                     return;
                  end if;
               end if;
            end;
         end if;
      end loop;

      --  2. Inventory live state to size the sealed Memory_Object capsule.
      Close_Standby_Capsule;
      for V in 1 .. Volume_List.Count (Volumes) loop
         declare
            Ep : constant CuBit.Handles.Endpoint := Binding (Volumes, V).Endpoint;
         begin
            if CuBit.Handles.Valid (Ep)
              and then Exported_Endpoint_Count < FHA.Max_Exported_Endpoints
            then
               Exported_Endpoint_Count := Exported_Endpoint_Count + 1;
               Exported_Endpoints (Exported_Endpoint_Count) := Ep;
               Vol_Ep_Slot (V) := Unsigned_16 (Exported_Endpoint_Count);
            end if;
         end;
      end loop;

      for S in Fs_Volumes.Backend_Slot loop
         if Fs_Volumes.Backend_Present (S)
           and then Exported_Endpoint_Count < FHA.Max_Exported_Endpoints
         then
            Exported_Endpoint_Count := Exported_Endpoint_Count + 1;
            Exported_Endpoints (Exported_Endpoint_Count) := Fs_Volumes.Backend_Endpoint (S);
            Backend_Ep_Slot (S) := Unsigned_16 (Exported_Endpoint_Count);
         end if;
      end loop;

      for slot in files'Range loop
         if files (slot).active or else files (slot).retired then
            Active_Handles := Active_Handles + 1;
         end if;
         if goneMarks (slot).gone then
            Gone_Count := Gone_Count + 1;
         end if;
      end loop;
      for I in orphans'Range loop
         if orphans (I).number /= VBP.No_Object then
            Orph_Count := Orph_Count + 1;
         end if;
      end loop;
      Locks.exportLocks (Lock_Items, Lock_Count);

      declare
         Num_Sections : constant := 5;
         Dir_End_Off  : constant Natural := Align8 (SHA.Header_Bytes + Num_Sections * SHA.Section_Entry_Bytes);
         Sec_Vol_Len  : constant Natural := FHA.Volume_Header_Bytes + Vol_Count * FHA.Volume_Record_Bytes;
         Sec_Hdl_Off  : constant Natural := Align8 (Dir_End_Off + Sec_Vol_Len);
         Sec_Hdl_Len  : constant Natural := FHA.Handle_Header_Bytes + Active_Handles * FHA.Handle_Record_Bytes;
         Sec_Gon_Off  : constant Natural := Align8 (Sec_Hdl_Off + Sec_Hdl_Len);
         Sec_Gon_Len  : constant Natural := Gone_Count * FHA.Gone_Record_Bytes;
         Sec_Orp_Off  : constant Natural := Align8 (Sec_Gon_Off + Sec_Gon_Len);
         Sec_Orp_Len  : constant Natural := Orph_Count * FHA.Orphan_Record_Bytes;
         Sec_Lck_Off  : constant Natural := Align8 (Sec_Orp_Off + Sec_Orp_Len);
         Sec_Lck_Len  : constant Natural := Lock_Count * FHA.Lock_Record_Bytes;
         Total_Bytes  : constant Natural := Align8 (Sec_Lck_Off + Sec_Lck_Len);
         Pages_Needed : constant Memory_Object_ABI.Page_Count :=
           Memory_Object_ABI.Page_Count ((Total_Bytes + Page_Bytes - 1) / Page_Bytes);
         Map_Addr     : System.Address := System.Null_Address;
         MO_Status    : Memory_Object_ABI.Outcome;
         Ignore_Unmap : Memory_Object_ABI.Outcome;
      begin
         MO_Status := MO.Create
           (Self => MO.Own_Process, Pages => Pages_Needed, Writable => True,
            Item => Standby_Capsule, Grant => True);
         if MO_Status /= Memory_Object_ABI.Done then
            SHA.Resume_From_Standby (Phase, OK);
            Replies.sendReply (sender, REPLY_NO_SPACE, 0);
            return;
         end if;

         MO_Status := MO.Map (Standby_Capsule, Writable => True, Address => Map_Addr);
         if MO_Status /= Memory_Object_ABI.Done or else Map_Addr = System.Null_Address then
            Close_Standby_Capsule;
            SHA.Resume_From_Standby (Phase, OK);
            Replies.sendReply (sender, REPLY_NO_SPACE, 0);
            return;
         end if;

         declare
            Buf : SHA.Byte_Buffer (0 .. Total_Bytes - 1)
              with Import, Address => Map_Addr;
            Hdr : SHA.Capsule_Header :=
              (Magic         => SHA.Capsule_Magic,
               ABI_Major_Ver => SHA.ABI_Major,
               ABI_Minor_Ver => SHA.ABI_Minor,
               Service_Kind  => SHA.Service_Filesystem,
               Digest_Alg    => SHA.Digest_Alg_SHA384,
               Flags         => 0,
               Generation    => msg.words (0),
               Total_Bytes   => Unsigned_64 (Total_Bytes),
               Section_Count => Num_Sections,
               Dir_Offset    => SHA.Header_Bytes,
               Source_PID    => To_Word (Registered_Driver (DRIVER_FS)),
               Timestamp_Ms  => CuBit.Monotonic.Milliseconds,
               Digest        => SHA.Zero_Digest);
            Cursor : Natural;
         begin
            Buf := [others => 0];
            SHA.Encode_Header (Buf, Hdr);
            SHA.Encode_Section_Entry
              (Buf, 0,
               (Kind => FHA.Sec_FS_Volumes, Version => FHA.Section_Version_V1,
                Flags => SHA.Section_Flag_Mandatory,
                Offset => Unsigned_64 (Dir_End_Off), Length => Unsigned_64 (Sec_Vol_Len)));
            SHA.Encode_Section_Entry
              (Buf, 1,
               (Kind => FHA.Sec_FS_Handles, Version => FHA.Section_Version_V1,
                Flags => SHA.Section_Flag_Mandatory,
                Offset => Unsigned_64 (Sec_Hdl_Off), Length => Unsigned_64 (Sec_Hdl_Len)));
            SHA.Encode_Section_Entry
              (Buf, 2,
               (Kind => FHA.Sec_FS_Gone_Marks, Version => FHA.Section_Version_V1,
                Flags => SHA.Section_Flag_Mandatory,
                Offset => Unsigned_64 (Sec_Gon_Off), Length => Unsigned_64 (Sec_Gon_Len)));
            SHA.Encode_Section_Entry
              (Buf, 3,
               (Kind => FHA.Sec_FS_Orphans, Version => FHA.Section_Version_V1,
                Flags => SHA.Section_Flag_Mandatory,
                Offset => Unsigned_64 (Sec_Orp_Off), Length => Unsigned_64 (Sec_Orp_Len)));
            SHA.Encode_Section_Entry
              (Buf, 4,
               (Kind => FHA.Sec_FS_Locks, Version => FHA.Section_Version_V1,
                Flags => SHA.Section_Flag_Mandatory,
                Offset => Unsigned_64 (Sec_Lck_Off), Length => Unsigned_64 (Sec_Lck_Len)));

            --  Encode Volumes section
            FHA.Encode_Volume_Meta
              (Buf, Dir_End_Off,
               (Volume_Count         => Unsigned_32 (Vol_Count),
                System_Volume        => Unsigned_32 (Volume_List.System_Volume (Volumes)),
                System_Rank          => Unsigned_8 (Volume_List.System_Rank'Pos (Volume_List.System_Choice (Volumes))),
                Default_Write_Volume => Unsigned_32 (Default_Write_Volume),
                Endpoint_Count       => Unsigned_16 (Exported_Endpoint_Count)));
            Cursor := Dir_End_Off + FHA.Volume_Header_Bytes;
            for V in 1 .. Volume_List.Count (Volumes) loop
               declare
                  Dev  : constant Device_Binding := Binding (Volumes, V);
                  Name : constant String := Volume_List.Name (Volumes, V);
                  Rec  : FHA.Volume_Record;
                  Flags : Unsigned_8 := 0;
               begin
                  if CuBit.Handles.Valid (Dev.Endpoint) then
                     Flags := Flags or FHA.Vol_Flag_Has_Endpoint;
                  end if;
                  if Contexts (V).Status = Admitted then
                     Flags := Flags or FHA.Vol_Flag_Admitted;
                     Rec.Backend_Kind    := VBP.To_Wire (Contexts (V).Fs.Kind);
                     Rec.Backend_Ep_Slot := Backend_Ep_Slot (Contexts (V).Fs.Slot);
                     Rec.Mount_ID        := Unsigned_64 (Contexts (V).Fs.ID);
                  end if;
                  Rec.Volume_Index := Unsigned_32 (V);
                  Rec.Name_Length := Name'Length;
                  Rec.Name (1 .. Name'Length) := Name;
                  Rec.Transfer_Pages := Unsigned_32 (Dev.Transfer_Pages);
                  Rec.Ready_Role := Dev.Ready_Role;
                  Rec.Flags := Flags;
                  Rec.Endpoint_Slot := Vol_Ep_Slot (V);
                  FHA.Encode_Volume_Record (Buf, Cursor, Rec);
                  Cursor := Cursor + FHA.Volume_Record_Bytes;
               end;
            end loop;

            --  Encode Handles section
            FHA.Encode_Handle_Meta
              (Buf, Sec_Hdl_Off,
               (Handle_Count  => Unsigned_32 (Active_Handles),
                Plain_Cursor  => Handles.currentPlainCursor,
                Version_Clock => Handles.currentVersionClock));
            Cursor := Sec_Hdl_Off + FHA.Handle_Header_Bytes;
            for slot in files'Range loop
               if files (slot).active or else files (slot).retired then
                  declare
                     F : FileEntry renames files (slot);
                     Flags : Unsigned_8 := 0;
                     H_Kind : Unsigned_8;
                  begin
                     if F.active then
                        Flags := Flags or FHA.Handle_Flag_Active;
                     end if;
                     if F.retired then
                        Flags := Flags or FHA.Handle_Flag_Retired;
                     end if;
                     if parkedIdle (slot) then
                        Flags := Flags or FHA.Handle_Flag_Parked_Idle;
                     end if;
                     case F.filesystemKind is
                        when CPIO_ARCHIVE       => H_Kind := FHA.FS_Kind_CPIO;
                        when ISO_FILESYSTEM     => H_Kind := FHA.FS_Kind_ISO;
                        when NINEP_FILESYSTEM   => H_Kind := FHA.FS_Kind_NineP;
                        when BACKEND_FILESYSTEM =>
                           if F.volume <= Volume_List.Count (Volumes)
                             and then Contexts (F.volume).Status = Admitted
                           then
                              case Contexts (F.volume).Fs.Kind is
                                 when VBP.Backend_Ext2 | VBP.Backend_Ext3 => H_Kind := FHA.FS_Kind_EXT2;
                                 when VBP.Backend_FAT32                   => H_Kind := FHA.FS_Kind_FAT32;
                                 when VBP.Backend_Bcachefs                => H_Kind := FHA.FS_Kind_Bcachefs;
                              end case;
                           else
                              H_Kind := FHA.FS_Kind_EXT2;
                           end if;
                     end case;
                     FHA.Encode_Handle_Record
                       (Buf, Cursor,
                        (Slot            => Unsigned_32 (slot),
                         Generation      => Unsigned_32 (F.generation),
                         Filesystem_Kind => H_Kind,
                         Object_Kind     => Unsigned_8 (Open_Object_Kind'Pos (F.objectKind)),
                         Open_Rights     => F.openRights,
                         Flags           => Flags,
                         Volume_Index    => Unsigned_32 (F.volume),
                         Inode_Num       => Unsigned_64 (F.inodeNum),
                         CPIO_File_Idx   => Unsigned_32 (F.cpioFileIdx),
                         Offset          => F.offset,
                         Owner_PID       => To_Word (F.ownerPID)));
                     Cursor := Cursor + FHA.Handle_Record_Bytes;
                  end;
               end if;
            end loop;

            --  Encode Gone marks section
            Cursor := Sec_Gon_Off;
            for slot in goneMarks'Range loop
               if goneMarks (slot).gone then
                  FHA.Encode_Gone_Record
                    (Buf, Cursor,
                     (Slot       => Unsigned_32 (slot),
                      Generation => Unsigned_32 (goneMarks (slot).generation),
                      Owner_PID  => To_Word (goneMarks (slot).ownerPID),
                      Reason     => Unsigned_8 (Volume_Gone_Reason'Pos (goneMarks (slot).reason))));
                  Cursor := Cursor + FHA.Gone_Record_Bytes;
               end if;
            end loop;

            --  Encode Orphans section
            Cursor := Sec_Orp_Off;
            for I in orphans'Range loop
               if orphans (I).number /= VBP.No_Object then
                  FHA.Encode_Orphan_Record
                    (Buf, Cursor,
                     (Volume_Index => Unsigned_32 (orphans (I).volume),
                      Inode_Num    => Unsigned_64 (orphans (I).number)));
                  Cursor := Cursor + FHA.Orphan_Record_Bytes;
               end if;
            end loop;

            --  Encode Locks section
            Cursor := Sec_Lck_Off;
            for I in 1 .. Lock_Count loop
               FHA.Encode_Lock_Record (Buf, Cursor, Lock_Items (I));
               Cursor := Cursor + FHA.Lock_Record_Bytes;
            end loop;

            --  Seal capsule with FIPS 180-4 SHA-384
            Compute_Capsule_Digest (Map_Addr, Total_Bytes, Hdr.Digest);
            SHA.Encode_Header (Buf, Hdr);
         end;

         Ignore_Unmap := MO.Unmap (Standby_Capsule);

         declare
            Reply_Msg : Message := NULL_MESSAGE;
            Cap_Copy  : constant IPC.Sent_Handles (1 .. 1) :=
              [1 => IPC.Copied (MO.Copy (Standby_Capsule, (Read => True, Grant => True, others => False)))];
            Res : IPC.Reply_Result;
         begin
            Reply_Msg.tag :=
              (label => REPLY_OK, length => 3, protocol => 0, ipc => <>, reserved => 0);
            Reply_Msg.words (0) := Unsigned_64 (Total_Bytes);
            Reply_Msg.words (1) := Unsigned_64 (Exported_Endpoint_Count);
            Reply_Msg.words (2) := Unsigned_64 (Active_Handles);
            Res := IPC.Reply_With (sender, Reply_Msg, Cap_Copy);
            if Res.Outcome /= IPC.Transferred then
               Close_Standby_Capsule;
               SHA.Resume_From_Standby (Phase, OK);
               Replies.sendReply (sender, REPLY_ERR, 0);
               return;
            end if;
         end;

         debugPrint ("FS Handoff: exported sealed SHA-384 capsule (" &
                     Natural'Image (Total_Bytes) & " B, volumes=" &
                     Natural'Image (Vol_Count) & ", handles=" &
                     Natural'Image (Active_Handles) & ", locks=" &
                     Natural'Image (Lock_Count) & "); entering Quiesced_Standby" & LF);
         CuBit.Console_Route.Flush;
      end;
   end handleHandoffExport;

   procedure handleHandoffExportEndpoints (sender : Process_ID; msg : Message) is
      Start_Idx : Natural;
      Batch     : Natural;
      Reply_Msg : Message := NULL_MESSAGE;
   begin
      if not isProcmgrSystem (sender, msg) or else Phase /= SHA.Phase_Quiesced_Standby then
         Replies.sendReply (sender, REPLY_ACCESS_DENIED, 0);
         return;
      end if;

      if msg.words (0) >= Unsigned_64 (Exported_Endpoint_Count) then
         Replies.sendReply (sender, REPLY_OK, 0);
         return;
      end if;

      Start_Idx := Natural (msg.words (0)) + 1;
      Batch := Natural'Min (IPC.Max_Message_Handles, Exported_Endpoint_Count - Start_Idx + 1);

      declare
         Sent : IPC.Sent_Handles (1 .. Batch);
         Res  : IPC.Reply_Result;
      begin
         for I in 1 .. Batch loop
            Sent (I) := IPC.Copied
              (CuBit.Handles.Copy
                 (Exported_Endpoints (Start_Idx + I - 1),
                  (Read => True, Write => True, Grant => True, others => False)));
         end loop;
         Reply_Msg.tag :=
           (label => REPLY_OK, length => 1, protocol => 0, ipc => <>, reserved => 0);
         Reply_Msg.words (0) := Unsigned_64 (Batch);
         Res := IPC.Reply_With (sender, Reply_Msg, Sent);
         if Res.Outcome /= IPC.Transferred then
            Replies.sendReply (sender, REPLY_ERR, 0);
         end if;
      end;
   end handleHandoffExportEndpoints;

   procedure handleHandoffAdoptEndpoints (sender : Process_ID; msg : Message) is
      Start_Idx : Natural;
      Offered   : IPC.Received_Handles;
   begin
      if not isProcmgrSystem (sender, msg) or else not IPC.Offers (msg) then
         Replies.sendReply (sender, REPLY_ACCESS_DENIED, 0);
         return;
      end if;

      if msg.words (0) >= Unsigned_64 (FHA.Max_Exported_Endpoints) then
         Replies.sendReply (sender, REPLY_ERR, 0);
         return;
      end if;

      Start_Idx := Natural (msg.words (0)) + 1;
      Offered := IPC.Take_Offered (sender, IPC.Max_Message_Handles);
      if Offered.Count = 0 or else Start_Idx + Offered.Count - 1 > FHA.Max_Exported_Endpoints then
         Replies.sendReply (sender, REPLY_ERR, 0);
         return;
      end if;

      for I in 1 .. Offered.Count loop
         declare
            Acc          : constant IPC.Accepted_Endpoint :=
              IPC.Accept_Endpoint (IPC.Carried_At (Offered, I));
            Ignore_Close : IPC.Close_Result;
         begin
            if not Acc.OK then
               for J in Start_Idx .. Start_Idx + I - 2 loop
                  if CuBit.Handles.Valid (Adopted_Endpoints (J)) then
                     Ignore_Close := IPC.Close (Adopted_Endpoints (J));
                     Adopted_Endpoints (J) := CuBit.Handles.No_Endpoint;
                  end if;
               end loop;
               Replies.sendReply (sender, REPLY_ERR, 0);
               return;
            end if;
            Adopted_Endpoints (Start_Idx + I - 1) := Acc.Value;
         end;
      end loop;

      Replies.sendReply (sender, REPLY_OK, Unsigned_64 (Offered.Count));
   end handleHandoffAdoptEndpoints;

   procedure handleHandoffAdopt (sender : Process_ID; msg : Message) is
      Offered      : IPC.Received_Handles;
      Acc_Mem      : IPC.Accepted_Memory;
      Capsule      : MO.Memory := MO.No_Memory;
      Map_Addr     : System.Address := System.Null_Address;
      MO_Status    : Memory_Object_ABI.Outcome;
      Ignore_Unmap : Memory_Object_ABI.Outcome;
      Ignore_Close : Boolean;
      Total_Bytes  : Natural;
      Restored_Vols : Natural := 0;
      Restored_Hdls : Natural := 0;
      Restored_Lcks : Natural := 0;

      procedure Cleanup_And_Fail (Code : Unsigned_32) is
      begin
         if Map_Addr /= System.Null_Address and then MO.Valid (Capsule) then
            Ignore_Unmap := MO.Unmap (Capsule);
            Map_Addr := System.Null_Address;
         end if;
         if MO.Valid (Capsule) then
            Ignore_Close := MO.Close (Capsule);
            Capsule := MO.No_Memory;
         end if;
         Replies.sendReply (sender, Code, 0);
      end Cleanup_And_Fail;
   begin
      if not isProcmgrSystem (sender, msg) or else not IPC.Offers (msg) then
         Replies.sendReply (sender, REPLY_ACCESS_DENIED, 0);
         return;
      end if;

      if msg.words (0) < SHA.Header_Bytes or else msg.words (0) > SHA.Max_Capsule_Bytes then
         Replies.sendReply (sender, REPLY_ERR, 0);
         return;
      end if;
      Total_Bytes := Natural (msg.words (0));

      Offered := IPC.Take_Offered (sender, 1);
      if Offered.Count /= 1 then
         Replies.sendReply (sender, REPLY_ERR, 0);
         return;
      end if;

      Acc_Mem := IPC.Accept_Memory (IPC.Carried_At (Offered, 1));
      if not Acc_Mem.OK then
         Replies.sendReply (sender, REPLY_ERR, 0);
         return;
      end if;
      Capsule := Acc_Mem.Value;

      if MO.Page_Count_Of (Capsule) * Page_Bytes < Unsigned_64 (Total_Bytes) then
         Cleanup_And_Fail (REPLY_ERR);
         return;
      end if;

      MO_Status := MO.Map (Capsule, Writable => False, Address => Map_Addr);
      if MO_Status /= Memory_Object_ABI.Done or else Map_Addr = System.Null_Address then
         Cleanup_And_Fail (REPLY_NO_SPACE);
         return;
      end if;

      declare
         Buf    : SHA.Byte_Buffer (0 .. Total_Bytes - 1)
           with Import, Address => Map_Addr;
         Hdr    : SHA.Capsule_Header;
         Dir    : SHA.Section_Directory;
         Status : SHA.Decode_Status;
         Calc   : SHA.Digest_Bytes;
      begin
         SHA.Decode_Header (Buf, Hdr, Status);
         if Status /= SHA.Status_OK
           or else Hdr.Service_Kind /= SHA.Service_Filesystem
           or else Hdr.Total_Bytes /= Unsigned_64 (Total_Bytes)
           or else (msg.words (1) /= 0 and then Hdr.Generation /= msg.words (1))
         then
            Cleanup_And_Fail (REPLY_ERR);
            return;
         end if;

         --  Constant-time FIPS 180-4 SHA-384 integrity verification
         Compute_Capsule_Digest (Map_Addr, Total_Bytes, Calc);
         if not SHA.Digests_Equal (Calc, Hdr.Digest) then
            debugPrint ("FS Handoff: SHA-384 capsule digest mismatch; refusing adopt" & LF);
            Cleanup_And_Fail (REPLY_ACCESS_DENIED);
            return;
         end if;

         SHA.Decode_And_Validate_Directory (Buf, Hdr, Dir, Status);
         if Status /= SHA.Status_OK then
            Cleanup_And_Fail (REPLY_ERR);
            return;
         end if;

         --  Pass 1: Restore volumes and re-attach block endpoints
         for S in 0 .. Natural (Hdr.Section_Count) - 1 loop
            if Dir (S).Kind = FHA.Sec_FS_Volumes
              and then Dir (S).Length >= FHA.Volume_Header_Bytes
            then
               declare
                  Off : constant Natural := Natural (Dir (S).Offset);
                  VM  : FHA.Volume_Meta;
                  OK  : Boolean;
                  Pos : Natural := Off + FHA.Volume_Header_Bytes;
               begin
                  FHA.Decode_Volume_Meta (Buf, Off, VM, OK);
                  if not OK
                    or else Unsigned_64 (FHA.Volume_Header_Bytes)
                            + Unsigned_64 (VM.Volume_Count) * FHA.Volume_Record_Bytes
                            > Dir (S).Length
                  then
                     Cleanup_And_Fail (REPLY_ERR);
                     return;
                  end if;

                  for I in 1 .. Natural (VM.Volume_Count) loop
                     declare
                        VR  : FHA.Volume_Record;
                        Vol : Volume_Reference := No_Volume;
                        Reg : Registration_Result;
                        Att : Boolean := False;
                        Adm : Admission_Result;
                     begin
                        FHA.Decode_Volume_Record (Buf, Pos, VR, OK);
                        if not OK then
                           Cleanup_And_Fail (REPLY_ERR);
                           return;
                        end if;
                        Pos := Pos + FHA.Volume_Record_Bytes;
                        Vol := Volume_List.Find (Volumes, VR.Name (1 .. VR.Name_Length));
                        if Vol = No_Volume then
                           Register
                             (Volumes, VR.Name (1 .. VR.Name_Length),
                              (Endpoint       => CuBit.Handles.No_Endpoint,
                               Ready_Role     => VR.Ready_Role,
                               Transfer_Pages => Transfer_Page_Count (VR.Transfer_Pages)),
                              Vol, Reg);
                           if Reg /= Registered then
                              Cleanup_And_Fail (REPLY_ERR);
                              return;
                           end if;
                        end if;
                        if VR.Backend_Ep_Slot in 1 .. FHA.Max_Exported_Endpoints
                          and then CuBit.Handles.Valid (Adopted_Endpoints (Natural (VR.Backend_Ep_Slot)))
                          and then VR.Backend_Kind in 1 .. 4
                        then
                           declare
                              BKind : VBP.Backend_Kind;
                              BValid : Boolean;
                              Reg_B : Boolean;
                           begin
                              VBP.From_Wire (VR.Backend_Kind, BKind, BValid);
                              if BValid then
                                 Fs_Volumes.Register_Backend
                                   (Fs_Volumes.Slot_Of_Kind (BKind),
                                    Adopted_Endpoints (Natural (VR.Backend_Ep_Slot)),
                                    Reg_B);
                                 if Reg_B then
                                    Adopted_Endpoints (Natural (VR.Backend_Ep_Slot)) :=
                                      CuBit.Handles.No_Endpoint;
                                 end if;
                              end if;
                           end;
                        end if;
                        if VR.Endpoint_Slot in 1 .. FHA.Max_Exported_Endpoints
                          and then CuBit.Handles.Valid (Adopted_Endpoints (Natural (VR.Endpoint_Slot)))
                        then
                           if not CuBit.Handles.Valid (Binding (Volumes, Vol).Endpoint) then
                              Volume_List.Attach
                                (Volumes, Vol, Adopted_Endpoints (Natural (VR.Endpoint_Slot)), Att);
                              if Att then
                                 Adopted_Endpoints (Natural (VR.Endpoint_Slot)) := CuBit.Handles.No_Endpoint;
                              end if;
                           end if;
                           if (VR.Flags and FHA.Vol_Flag_Admitted) /= 0 then
                              declare
                                 BKind    : VBP.Backend_Kind;
                                 BValid   : Boolean;
                                 Restored : Boolean := False;
                              begin
                                 if VR.Mount_ID /= 0 and then VR.Backend_Kind in 1 .. 4 then
                                    VBP.From_Wire (VR.Backend_Kind, BKind, BValid);
                                    if BValid then
                                       Fs_Volumes.Restore_Mount
                                         (Contexts (Volume_Index (Vol)).Fs,
                                          BKind,
                                          VBP.Mount_ID (VR.Mount_ID),
                                          Unsigned_64 (VR.Transfer_Pages),
                                          Restored);
                                       if Restored then
                                          Contexts (Volume_Index (Vol)).Status := Admitted;
                                       end if;
                                    end if;
                                 end if;
                                 if not Restored then
                                    Storage.ensureVolume (Volume_Index (Vol), Adm);
                                 end if;
                              end;
                           end if;
                        end if;
                        Restored_Vols := Restored_Vols + 1;
                     end;
                  end loop;

                  if VM.System_Volume in 1 .. Unsigned_32 (Volume_List.Count (Volumes))
                    and then VM.System_Rank in 1 .. 3
                  then
                     Choose_System
                       (Volumes, Volume_Index (VM.System_Volume),
                        Volume_List.System_Rank'Val (Natural (VM.System_Rank)));
                  end if;
                  if VM.Default_Write_Volume <= Unsigned_32 (Volume_List.Count (Volumes)) then
                     Default_Write_Volume := Volume_Reference (VM.Default_Write_Volume);
                  end if;
               end;
            end if;
         end loop;

         --  Pass 2: Restore open handles + re-hydrate Open_Inodes from disk
         for S in 0 .. Natural (Hdr.Section_Count) - 1 loop
            if Dir (S).Kind = FHA.Sec_FS_Handles
              and then Dir (S).Length >= FHA.Handle_Header_Bytes
            then
               declare
                  Off : constant Natural := Natural (Dir (S).Offset);
                  HM  : FHA.Handle_Meta;
                  OK  : Boolean;
                  Pos : Natural := Off + FHA.Handle_Header_Bytes;
               begin
                  FHA.Decode_Handle_Meta (Buf, Off, HM, OK);
                  if not OK
                    or else Unsigned_64 (FHA.Handle_Header_Bytes)
                            + Unsigned_64 (HM.Handle_Count) * FHA.Handle_Record_Bytes
                            > Dir (S).Length
                  then
                     Cleanup_And_Fail (REPLY_ERR);
                     return;
                  end if;

                  Handles.restoreCursorAndClock (HM.Plain_Cursor, HM.Version_Clock);
                  for I in 1 .. Natural (HM.Handle_Count) loop
                     declare
                        HR      : FHA.Handle_Record;
                        Slot    : Handle_Slot;
                        FS_K    : Filesystem_Kind;
                     begin
                        FHA.Decode_Handle_Record (Buf, Pos, HR, OK);
                        if not OK then
                           Cleanup_And_Fail (REPLY_ERR);
                           return;
                        end if;
                        Pos := Pos + FHA.Handle_Record_Bytes;
                        Slot := Handle_Slot (HR.Slot);
                        case HR.Filesystem_Kind is
                           when FHA.FS_Kind_CPIO  => FS_K := CPIO_ARCHIVE;
                           when FHA.FS_Kind_ISO   => FS_K := ISO_FILESYSTEM;
                           when FHA.FS_Kind_NineP => FS_K := NINEP_FILESYSTEM;
                           when others            => FS_K := BACKEND_FILESYSTEM;
                        end case;
                        files (Slot) :=
                          (active         => (HR.Flags and FHA.Handle_Flag_Active) /= 0,
                           retired        => (HR.Flags and FHA.Handle_Flag_Retired) /= 0,
                           generation     => Codes.Generation (HR.Generation),
                           filesystemKind => FS_K,
                           volume         => Volume_Index (HR.Volume_Index),
                           inodeNum       => VBP.Volume_Object_ID (HR.Inode_Num),
                           cpioFileIdx    => Natural (HR.CPIO_File_Idx),
                           hostHandle     => 0,
                           hostSize       => 0,
                           hostQid        => 0,
                           offset         => HR.Offset,
                           ownerPID       => From_Word (HR.Owner_PID),
                           openRights     => HR.Open_Rights,
                           objectKind     => Open_Object_Kind'Val (Natural (HR.Object_Kind)));
                        parkedIdle (Slot) := (HR.Flags and FHA.Handle_Flag_Parked_Idle) /= 0;

                        --  Re-hydrate shared Open_Inodes & directory attributes from backend
                        if files (Slot).active
                          and then files (Slot).filesystemKind = BACKEND_FILESYSTEM
                          and then files (Slot).volume <= Volume_List.Count (Volumes)
                          and then Contexts (files (Slot).volume).Status = Admitted
                        then
                           declare
                              Attr : VBP.Object_Attr_Record := VBP.Null_Object_Attr;
                              St   : Unsigned_32;
                              Att  : Open_Inodes.Attach_Result;
                              use type Open_Inodes.Attach_Result;
                           begin
                              Fs_Volumes.Stat_Object
                                (Contexts (files (Slot).volume).Fs,
                                 files (Slot).inodeNum, Attr, St);
                              if St = REPLY_OK then
                                 if files (Slot).objectKind = FILE_OBJECT then
                                    Open_Inodes.Attach
                                      (inodeObjects,
                                       Open_Inodes.Owner_Index (Slot),
                                       (files (Slot).volume, files (Slot).inodeNum),
                                       Attr, Att, Open_Inodes.Allow_Sharing);
                                    if Att not in Open_Inodes.Created | Open_Inodes.Shared then
                                       debugPrint ("FS Handoff: Open_Inodes re-hydrate warning on slot" &
                                                   Handle_Slot'Image (Slot) & LF);
                                    end if;
                                 elsif files (Slot).objectKind = DIRECTORY_OBJECT
                                   and then Slot < EXTENDED_HANDLES
                                 then
                                    extras (Slot).directoryInode := Attr;
                                 end if;
                              end if;
                           end;
                        end if;
                        Restored_Hdls := Restored_Hdls + 1;
                     end;
                  end loop;
               end;
            end if;
         end loop;

         --  Pass 3: Restore Gone marks, Orphans, and consistent Advisory Locks
         for S in 0 .. Natural (Hdr.Section_Count) - 1 loop
            if Dir (S).Kind = FHA.Sec_FS_Gone_Marks then
               declare
                  Count : constant Natural := Natural (Dir (S).Length / FHA.Gone_Record_Bytes);
                  Pos   : Natural := Natural (Dir (S).Offset);
                  GR    : FHA.Gone_Record;
                  OK    : Boolean;
               begin
                  for I in 1 .. Count loop
                     FHA.Decode_Gone_Record (Buf, Pos, GR, OK);
                     if not OK or else GR.Reason > Volume_Gone_Reason'Pos (Volume_Gone_Reason'Last) then
                        Cleanup_And_Fail (REPLY_ERR);
                        return;
                     end if;
                     Pos := Pos + FHA.Gone_Record_Bytes;
                     goneMarks (Handle_Slot (GR.Slot)) :=
                       (gone       => True,
                        reason     => Volume_Gone_Reason'Val (Natural (GR.Reason)),
                        generation => Codes.Generation (GR.Generation),
                        ownerPID   => From_Word (GR.Owner_PID));
                  end loop;
               end;
            elsif Dir (S).Kind = FHA.Sec_FS_Orphans then
               declare
                  Count : constant Natural := Natural (Dir (S).Length / FHA.Orphan_Record_Bytes);
                  Pos   : Natural := Natural (Dir (S).Offset);
                  ORec  : FHA.Orphan_Record;
                  OK    : Boolean;
               begin
                  orphans := [others => NO_ORPHAN];
                  orphanCount := 0;
                  for I in 1 .. Natural'Min (Count, MAX_OPEN_FILES) loop
                     FHA.Decode_Orphan_Record (Buf, Pos, ORec, OK);
                     if not OK then
                        Cleanup_And_Fail (REPLY_ERR);
                        return;
                     end if;
                     Pos := Pos + FHA.Orphan_Record_Bytes;
                     orphans (I - 1) :=
                       (Volume_Index (ORec.Volume_Index), VBP.Volume_Object_ID (ORec.Inode_Num));
                     orphanCount := orphanCount + 1;
                  end loop;
               end;
            elsif Dir (S).Kind = FHA.Sec_FS_Locks then
               declare
                  Count : constant Natural := Natural (Dir (S).Length / FHA.Lock_Record_Bytes);
                  Pos   : Natural := Natural (Dir (S).Offset);
                  OK    : Boolean;
               begin
                  if Count > FHA.Max_Locks then
                     Cleanup_And_Fail (REPLY_ERR);
                     return;
                  end if;
                  if Count > 0 then
                     declare
                        Items : FHA.Lock_Record_Array (1 .. Count);
                     begin
                        for I in 1 .. Count loop
                           FHA.Decode_Lock_Record (Buf, Pos, Items (I), OK);
                           if not OK then
                              Cleanup_And_Fail (REPLY_ERR);
                              return;
                           end if;
                           Pos := Pos + FHA.Lock_Record_Bytes;
                        end loop;
                        Locks.adoptLocks (Items, OK);
                        if not OK then
                           Cleanup_And_Fail (REPLY_ERR);
                           return;
                        end if;
                        Restored_Lcks := Count;
                     end;
                  end if;
               end;
            end if;
         end loop;
      end;

      Ignore_Unmap := MO.Unmap (Capsule);
      Ignore_Close := MO.Close (Capsule);

      debugPrint ("FS Handoff: adopted SHA-384 capsule (volumes=" &
                  Natural'Image (Restored_Vols) & ", handles=" &
                  Natural'Image (Restored_Hdls) & ", locks=" &
                  Natural'Image (Restored_Lcks) & ")" & LF);
      CuBit.Console_Route.Flush;

      declare
         Answer : Message := NULL_MESSAGE;
         Ignore : Unsigned_64;
      begin
         Answer.tag :=
           (label => REPLY_OK, length => 3, protocol => 0, ipc => <>, reserved => 0);
         Answer.words (0) := Unsigned_64 (Restored_Vols);
         Answer.words (1) := Unsigned_64 (Restored_Hdls);
         Answer.words (2) := Unsigned_64 (Restored_Lcks);
         Ignore := reply (sender, Answer);
      end;
   end handleHandoffAdopt;

   procedure handleHandoffResume (sender : Process_ID; msg : Message) is
      OK : Boolean;
   begin
      if not isProcmgrSystem (sender, msg) then
         Replies.sendReply (sender, REPLY_ACCESS_DENIED, 0);
         return;
      end if;

      SHA.Resume_From_Standby (Phase, OK);
      if not OK then
         Replies.sendReply (sender, REPLY_ERR, 0);
         return;
      end if;

      Close_Standby_Capsule;
      debugPrint ("FS Handoff: rolled back from Quiesced_Standby -> Running" & LF);
      CuBit.Console_Route.Flush;
      Replies.sendReply (sender, REPLY_OK, 0);
   end handleHandoffResume;

   procedure handleHandoffCommit (sender : Process_ID; msg : Message) is
      OK : Boolean;
   begin
      if not isProcmgrSystem (sender, msg) then
         Replies.sendReply (sender, REPLY_ACCESS_DENIED, 0);
         return;
      end if;

      SHA.Commit_Cutover (Phase, OK);
      if not OK then
         Replies.sendReply (sender, REPLY_ERR, 0);
         return;
      end if;

      Close_Standby_Capsule (Revoke_Object => False);
      Exit_Requested := True;
      debugPrint ("FS Handoff: cutover committed; predecessor exiting cleanly" & LF);
      CuBit.Console_Route.Flush;
      Replies.sendReply (sender, REPLY_OK, 0);
   end handleHandoffCommit;

   function Ordinal_Image (Ordinal : Fs_Attachments.Device_Ordinal) return String is
      Img : constant String := Fs_Attachments.Device_Ordinal'Image (Ordinal);
   begin
      return Img (Img'First + 1 .. Img'Last);
   end Ordinal_Image;

   procedure handleRebindStorage (sender : Process_ID; msg : Message) is
      Device       : Unsigned_64;
      Ordinal      : Fs_Attachments.Device_Ordinal;
      Volume       : Volume_Reference := No_Volume;
      Old_Ep       : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
      Rebound      : Boolean := False;
      Rebind_Lbl   : Unsigned_32 := REPLY_OK;
      Ignore_Close : IPC.Close_Result;
   begin
      if sender = No_Process
        or else (sender /= Registered_Driver (DRIVER_DEVMGR)
                 and then sender /= Registered_Driver (DRIVER_PROCMGR))
        or else msg.tag.length /= Fs_Attachments.Rebind_Words
        or else not IPC.Offers (msg)
        or else msg.words (1) > Fs_Attachments.Maximum_Ordinal
      then
         Replies.sendReply (sender, REPLY_ERR, 0);
         return;
      end if;

      Device := msg.words (0);
      Ordinal := Fs_Attachments.Device_Ordinal (msg.words (1));

      if Device = Fs_Attachments.Device_Code (Fs_Attachments.ATA_Device) and then Ordinal = 0 then
         Volume := Volume_List.Find (Volumes, "ata:0");
      elsif Device = Fs_Attachments.Device_Code (Fs_Attachments.NVMe_Device) then
         Volume := Volume_List.Find (Volumes, "nvme:" & Ordinal_Image (Ordinal));
      elsif Device = Fs_Attachments.Device_Code (Fs_Attachments.UFS_Device) then
         Volume := Volume_List.Find (Volumes, "ufs:" & Ordinal_Image (Ordinal));
      elsif Device = Fs_Attachments.Device_Code (Fs_Attachments.USB_Disk_Device) then
         Volume := Volume_List.Find (Volumes, "usb:" & Ordinal_Image (Ordinal));
      end if;

      declare
         Offered : constant IPC.Accepted_Endpoint :=
           IPC.Accept_Endpoint (IPC.Carried_At (IPC.Take_Offered (sender, 1), 1));
      begin
         if not Offered.OK or else Volume = No_Volume then
            if Offered.OK then
               Ignore_Close := IPC.Close (Offered.Value);
            end if;
            Replies.sendReply (sender, REPLY_ERR, 0);
            return;
         end if;

         --  Tell the owning backend to flush and transparently rebind its block
         --  ring to the successor block driver while keeping mount & handles live.
         if Contexts (Volume).Status = Admitted then
            Fs_Volumes.Rebind_Volume (Contexts (Volume).Fs, Offered.Value, Rebind_Lbl);
            if Rebind_Lbl /= REPLY_OK then
               Ignore_Close := IPC.Close (Offered.Value);
               Replies.sendReply (sender, REPLY_IO_ERROR, 0);
               return;
            end if;
         end if;

         Volume_List.Rebind (Volumes, Volume, Offered.Value, Old_Ep, Rebound);
         if not Rebound then
            Ignore_Close := IPC.Close (Offered.Value);
            Replies.sendReply (sender, REPLY_ERR, 0);
            return;
         end if;

         if CuBit.Handles.Valid (Old_Ep) then
            Ignore_Close := IPC.Close (Old_Ep);
         end if;

         debugPrint ("FS Rebind: seamlessly switched " &
                     Volume_List.Name (Volumes, Volume) &
                     " to successor block driver (all open handles preserved)" & LF);
         CuBit.Console_Route.Flush;
         Replies.sendReply (sender, REPLY_OK, 0);
      end;
   end handleRebindStorage;

   procedure handleFlushStorage (sender : Process_ID; msg : Message) is
      Stat      : VBP.Volume_Stat_Record;
      Stat_Lbl  : Unsigned_32;
      Dirty     : Boolean;
      Flush_Lbl : Unsigned_32;
   begin
      if sender = No_Process
        or else (sender /= Registered_Driver (DRIVER_DEVMGR)
                 and then sender /= Registered_Driver (DRIVER_PROCMGR))
        or else msg.senderDomain /= Domain_Identities.System_Domain
      then
         Replies.sendReply (sender, REPLY_ACCESS_DENIED, 0);
         return;
      end if;

      for q in clientQueues'Range loop
         if clientQueues (q).owner /= No_Process then
            Delegations.harvestOwner (q);
         end if;
      end loop;
      for V in 1 .. Volume_List.Count (Volumes) loop
         if Contexts (V).Status = Admitted then
            Fs_Volumes.Stat_Volume (Contexts (V).Fs, Stat, Stat_Lbl);
            if Stat_Lbl /= REPLY_OK then
               Replies.sendReply (sender, REPLY_IO_ERROR, 0);
               return;
            end if;
            if Stat.Dirty_Flag /= 0 then
               Fs_Volumes.Flush_Volume (Contexts (V).Fs, VBP.Flush_Sync, Dirty, Flush_Lbl);
               if Flush_Lbl /= REPLY_OK then
                  Replies.sendReply (sender, REPLY_IO_ERROR, 0);
                  return;
               end if;
            end if;
         end if;
      end loop;
      Replies.sendReply (sender, REPLY_OK, 0);
   end handleFlushStorage;

end Fs_Server.Handoff;
