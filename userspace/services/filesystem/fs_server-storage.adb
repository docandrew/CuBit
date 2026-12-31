with CuBit.Block_Devices;
with CuBit.Block_Ring_Client;
with CuBit.Handles.IPC;
with Fs_Attachments;
with Startup;
with CuBit.Volume_Descriptions;
with Ext2_Support;
with Fs_Partitions;
with ISO9660;
with NineP_Host;
with CuBit.Host_Share_Protocol;
with Fs_Path_Checks;
with Fs_Reply_Labels;
with CuBit.File_Access;
with CuBit.Filesystem_Places;
with Fs_Server.Access_Control; use Fs_Server.Access_Control;
with Fs_Server.Delegations; use Fs_Server.Delegations;
with Fs_Server.Replies; use Fs_Server.Replies;
with Fs_Server.Watches; use Fs_Server.Watches;
with CuBit.System_Stops;
with CuBit.Console_Route;
with Fs_Volumes; use type Fs_Volumes.Volume_Format;
with Fat32;
with CuBit.Volume_Ejection;
with Fs_Server.Handles; use Fs_Server.Handles;

package body Fs_Server.Storage is

   package Labels renames Fs_Reply_Labels;

   use type Ext2.Flush_Status;
   use ASCII;

   FS_PAGE_SIZE : constant := 4096;

   --  The volume a block device attaches as: "<kind>:<ordinal>", where
   --  the ordinal is its controller's place among those of its kind in PCI
   --  location order (Fs_Attachments). @nvme:0 is registered at startup;
   --  another NVMe controller's volume is registered when it attaches.
   --  The ATA channel is one device.
   NVMe_Volume_Prefix : constant String := "nvme:";
   NVMe_Transfer_Pages : constant Transfer_Page_Count := 128;
   --  A UFS disk: one slot's buffer (64 KiB) per transfer.
   UFS_Volume_Prefix : constant String := "ufs:";
   UFS_Transfer_Pages : constant Transfer_Page_Count := 16;
   --  xhci.drv moves at most its 32 KiB bounce buffer per command.
   USB_Volume_Prefix : constant String := "usb:";
   USB_Transfer_Pages : constant Transfer_Page_Count := 8;

   --  Generic endpoint admission. The registry role is only a boot-order hint;
   --  grant creation is authorized by the endpoint already installed by devmgr.
   procedure ensureVolume (Volume : Volume_Index; Result : out Admission_Result) is
      Device : constant Device_Binding := Binding (Volumes, Volume);
      Context : Volume_Context renames Contexts (Volume);
      Loan_OK : Boolean;
      Provider : Process_ID;
   begin
      Result := Context.Status;
      if Context.Status /= Provider_Not_Ready then
         return;
      end if;
      if not CuBit.Handles.Valid (Device.Endpoint) then
         return; -- not attached yet
      end if;
      if Device.Ready_Role /= 0 then
         Provider := Registered_Driver (Device.Ready_Role);
         if Provider = No_Process then
            return; -- not supplied yet; no session or identity was replaced
         end if;
      end if;
      if not CuBit.Memory_Loans.Ready (Context.Loan)
        or else CuBit.Block_Ring_Client.Slot_For (Device.Endpoint) = 0
      then
         declare
            Ring_Slot : Unsigned_32 := 0;
            Read_Base : System.Address := System.Null_Address;
         begin
            CuBit.Block_Ring_Client.Open_For_Endpoint
              (Endpoint   => Device.Endpoint,
               Data_Pages => Unsigned_64 (Device.Transfer_Pages),
               Loan       => Context.Loan,
               Write_Base => Context.Buffer,
               Read_Base  => Read_Base,
               Ring_Slot  => Ring_Slot,
               OK         => Loan_OK);
            if not Loan_OK
              or else Ring_Slot = 0
              or else System."=" (Read_Base, System.Null_Address)
              or else System."=" (Context.Buffer, System.Null_Address)
            then
               CuBit.Block_Ring_Client.Close_For_Endpoint (Device.Endpoint);
               CuBit.Memory_Loans.Close (Context.Loan);
               Context.Buffer := System.Null_Address;
               Result := Insufficient_Resources;
               return;
            end if;
         end;
      end if;
      --  A GPT disk's volume is its Linux filesystem partition.
      declare
         Window : Ext2.Volume_Window;
         Found : Fs_Partitions.Window_Result;
         use type Fs_Partitions.Window_Result;
      begin
         Fs_Partitions.Find_Root
           (Device.Endpoint, Context.Loan, Context.Buffer,
            Unsigned_32 (Device.Transfer_Pages) * FS_PAGE_SIZE, Window, Found);
         if Found in Fs_Partitions.Whole_Device | Fs_Partitions.Partition then
            Fs_Volumes.initBlockDevice
              (Context.Fs, Device.Endpoint, Unsigned_64 (Volume), Context.Loan, Context.Buffer,
               Unsigned_32 (Device.Transfer_Pages) * FS_PAGE_SIZE, Window, Result);
         else
            Result := (if Found = Fs_Partitions.Device_Error then Device_Error
                       else Unsupported_Filesystem);
         end if;
      end;
      Context.Status := Result;
      bumpNamespace;   --  names on this volume resolve anew
      if Result = Admitted then
         debugPrint ("FS Server: volume " & Volume_List.Name (Volumes, Volume) &
                     " ready. (persistent ring)" & LF);
      else
         CuBit.Block_Ring_Client.Close_For_Endpoint (Device.Endpoint);
         CuBit.Memory_Loans.Close (Context.Loan);
         Context.Buffer := System.Null_Address;
         debugPrint ("FS Server: volume " & Volume_List.Name (Volumes, Volume) &
                     " rejected: " & Description (Result) & LF);
      end if;
   end ensureVolume;

   procedure mountBootImage (address, size : Unsigned_64) is
   begin
      if address = 0 then
         debugPrint ("FS Server: No ramdisk found, disk-only mode." & LF);
         cpioOk := False;
         return;
      end if;
      debugPrint ("FS Server: Got ramdisk, initializing CPIO..." & LF);

      Cpio.init (cpioArchive, toAddr (address), size, cpioOk);
      if not cpioOk then
         debugPrint ("FS Server: Invalid CPIO archive on ramdisk." & LF);
      elsif Cpio.findFile (cpioArchive, "live-rw.ext2") < cpioArchive.count then
         --  With a RAM block driver serving the writable seed (mem:0), the
         --  archive's copy is not ours to read: devmgr released those pages
         --  and did not map them here. Withhold the entry before any open.
         if Startup.Ramdisk.Present then
            Cpio.withhold (cpioArchive, Cpio.findFile (cpioArchive, "live-rw.ext2"));
         end if;
         declare
            Result : Registration_Result;
            admission : Admission_Result;
         begin
            Register
              (Volumes, "mem:0",
               (Endpoint => (if Startup.Ramdisk.Present then Startup.Ramdisk.Value
                             else CuBit.Handles.No_Endpoint),
                Ready_Role => 0, Transfer_Pages => 128),
               Default_Write_Volume, Result);
            if Result = Registered then
               --  The live medium's RAM root is its system volume.
               Choose_System (Volumes, Volume_Index (Default_Write_Volume), Live_Root);
               ensureVolume (Volume_Index (Default_Write_Volume), admission);
               if admission = Admitted then
                  debugPrint ("FS Server: Writable memory filesystem ready." & LF);
               end if;
            end if;
         end;
      end if;
   end mountBootImage;

   procedure registerVolumes (ok : out Boolean) is
      Volume : Volume_Reference;
      Result : Registration_Result;
   begin
      ok := False;
      Register (Volumes, "ata:0",
        (Endpoint => CuBit.Handles.No_Endpoint, Ready_Role => DRIVER_ATA, Transfer_Pages => 8),
        Volume, Result);
      if Result /= Registered then
         debugPrint ("FS Server: volume list initialization failed." & LF);
         return;
      end if;
      Register (Volumes, NVMe_Volume_Prefix & "0",
        (Endpoint => CuBit.Handles.No_Endpoint, Ready_Role => DRIVER_NVME,
         Transfer_Pages => NVMe_Transfer_Pages),
        Volume, Result);
      if Result /= Registered then
         debugPrint ("FS Server: volume list initialization failed." & LF);
         return;
      end if;
      --  The development disk is the system volume unless a live RAM root
      --  or an installed root outranks it.
      Choose_System (Volumes, Volume, Development_Disk);
      ok := True;
   end registerVolumes;

   function Ordinal_Image (Ordinal : Fs_Attachments.Device_Ordinal) return String is
      Image : constant String := Fs_Attachments.Device_Ordinal'Image (Ordinal);
   begin
      return Image (Image'First + 1 .. Image'Last);
   end Ordinal_Image;

   procedure handleAttach (sender : Process_ID; msg : Message) is
      Device : Unsigned_64;
      Ordinal : Fs_Attachments.Device_Ordinal;
      Attached : Boolean := False;
      Volume : Volume_Reference := No_Volume;
      Result : Registration_Result;
      System_Disk : Boolean;
      Repeated : Boolean := False;
   begin
      if sender = No_Process or else sender /= Registered_Driver (DRIVER_DEVMGR)
        or else msg.tag.length /= Fs_Attachments.Attach_Words
        or else not CuBit.Handles.IPC.Offers (msg)
        or else msg.words (1) > Fs_Attachments.Maximum_Ordinal
        or else msg.words (2) not in Fs_Attachments.Data_Disk | Fs_Attachments.System_Disk
      then
         sendReply (sender, REPLY_ERR, 0);
         return;
      end if;
      Device := msg.words (0);
      Ordinal := Fs_Attachments.Device_Ordinal (msg.words (1));
      System_Disk := msg.words (2) = Fs_Attachments.System_Disk;
      declare
         Offered : constant CuBit.Handles.IPC.Accepted_Endpoint :=
           CuBit.Handles.IPC.Accept_Endpoint (CuBit.Handles.IPC.Carried_At (CuBit.Handles.IPC.Take_Offered (sender, 1), 1));
      begin
         if Offered.OK then
            if Device = Fs_Attachments.Device_Code (Fs_Attachments.Optical_Device) then
               --  One optical volume (@cd:0): the first drive devmgr attaches.
               ISO9660.Attach (Offered.Value, Attached);
            elsif Device = Fs_Attachments.Device_Code (Fs_Attachments.Host_Share_Device) then
               --  VM host folder share (@vmhost) served by virtio-9p.drv.
               NineP_Host.Attach (Offered.Value, Attached);
               if Attached then
                  bumpNamespace;
               end if;
            elsif Device = Fs_Attachments.Device_Code (Fs_Attachments.ATA_Device) then
               if Ordinal = 0 then
                  Volume := Volume_List.Find (Volumes, "ata:0");
               end if;
            elsif Device in Fs_Attachments.Device_Code (Fs_Attachments.NVMe_Device)
                          | Fs_Attachments.Device_Code (Fs_Attachments.UFS_Device)
                          | Fs_Attachments.Device_Code (Fs_Attachments.USB_Disk_Device)
            then
               declare
                  UFS : constant Boolean :=
                    Device = Fs_Attachments.Device_Code (Fs_Attachments.UFS_Device);
                  USB : constant Boolean :=
                    Device = Fs_Attachments.Device_Code (Fs_Attachments.USB_Disk_Device);
                  Name : constant String :=
                    (if UFS then UFS_Volume_Prefix elsif USB then USB_Volume_Prefix
                     else NVMe_Volume_Prefix) & Ordinal_Image (Ordinal);
               begin
                  Volume := Volume_List.Find (Volumes, Name);
                  if Volume = No_Volume then
                     Register (Volumes, Name,
                       (Endpoint => CuBit.Handles.No_Endpoint, Ready_Role => 0,
                        Transfer_Pages => (if UFS then UFS_Transfer_Pages
                                           elsif USB then USB_Transfer_Pages
                                           else NVMe_Transfer_Pages)),
                       Volume, Result);
                     if Result /= Registered then
                        debugPrint ("FS Server: volume " & Name & " not registered" & LF);
                        Volume := No_Volume;
                     end if;
                  end if;
               end;
            end if;
            if Volume /= No_Volume then
               Volume_List.Attach (Volumes, Volume, Offered.Value, Attached);
               if Attached then
                  if System_Disk then
                     --  An installed system's root (storage.system-volume).
                     Choose_System (Volumes, Volume, Installed_Root);
                     debugPrint ("FS Server: @system is @" & Volume_List.Name (Volumes, Volume) & LF);
                  end if;
                  bumpNamespace;   --  a new volume's names resolve
               end if;
            end if;
            if not Attached then
               --  devmgr repeats an attach it got no answer to in time
               --  (FS-034): the name is attached already, so it is OK.
               Repeated := Volume /= No_Volume and then
                 Device = Fs_Attachments.Device_Code (Fs_Attachments.USB_Disk_Device) and then
                 CuBit.Handles.Valid (Binding (Volumes, Volume).Endpoint);
               declare
                  Ignore : constant CuBit.Handles.IPC.Close_Result :=
                    CuBit.Handles.IPC.Close (Offered.Value);
               begin
                  null;
               end;
            end if;
         end if;
      end;
      sendReply (sender, (if Attached or else Repeated then REPLY_OK else REPLY_ERR), 0);
   end handleAttach;

   ---------------------------------------------------------------------------
   --  FS-034: removable volumes go away (pulled out, or ejected).
   ---------------------------------------------------------------------------

   function Removable (Volume : Volume_Index) return Boolean is
      Name : constant String := Volume_List.Name (Volumes, Volume);
   begin
      return Name'Length > USB_Volume_Prefix'Length
        and then Name (Name'First .. Name'First + USB_Volume_Prefix'Length - 1) = USB_Volume_Prefix;
   end Removable;

   function Open_On (Volume : Volume_Index) return Natural is
      Count : Natural := 0;
   begin
      for slot in files'Range loop
         if files (slot).active and then files (slot).volume = Volume
           and then files (slot).filesystemKind = EXT2_FILESYSTEM
           and then not parkedIdle (slot)
         then
            Count := Count + 1;
         end if;
      end loop;
      return Count;
   end Open_On;

   --  Volume's device is gone or ejected: every handle on it is closed
   --  (its owner hears Reason), its watches end, its unlinked-but-held
   --  files, versions, caches and grant are forgotten, and its endpoint is
   --  closed. The name stays, for the next attach; nothing of this disk
   --  can reach the next one (ext2 and FAT32 admission discard the name
   --  and block caches of the volume's key before they read anything).
   procedure forgetVolume (Volume : Volume_Index; Reason : Volume_Gone_Reason) is
      Context : Volume_Context renames Contexts (Volume);
      Old : CuBit.Handles.Endpoint;
      Detached : Boolean;
      Closed : Natural := 0;
   begin
      --  A held unlinked file is not reclaimed on a disk that is gone
      --  (fsck reclaims it on ext2).
      for orphan of orphans loop
         if orphan.number /= 0 and then orphan.volume = Volume then
            orphan := NO_ORPHAN;
            orphanCount := orphanCount - 1;
         end if;
      end loop;
      for slot in files'Range loop
         if files (slot).active and then files (slot).volume = Volume
           and then files (slot).filesystemKind = EXT2_FILESYSTEM
         then
            closeForGone (slot, Reason);
            Closed := Closed + 1;
         end if;
      end loop;
      endVolumeWatches (Volume);
      forgetVolumeVersions (Volume);
      if Context.Status = Admitted then
         Fs_Volumes.Retire (Context.Fs);
      end if;
      if CuBit.Handles.Valid (Binding (Volumes, Volume).Endpoint) then
         CuBit.Block_Ring_Client.Close_For_Endpoint (Binding (Volumes, Volume).Endpoint);
      end if;
      if CuBit.Memory_Loans.Ready (Context.Loan) then
         CuBit.Memory_Loans.Close (Context.Loan);
      end if;
      Context := (Status => Provider_Not_Ready, Buffer => System.Null_Address, others => <>);
      Volume_List.Detach (Volumes, Volume, Old, Detached);
      if Detached and then CuBit.Handles.Valid (Old) then
         declare
            Ignore : constant CuBit.Handles.IPC.Close_Result := CuBit.Handles.IPC.Close (Old);
         begin
            null;
         end;
      end if;
      bumpNamespace;
      debugPrint ("FS Server: @" & Volume_List.Name (Volumes, Volume) &
                  (case Reason is
                     when Volume_Removed => " removed",
                     when Volume_Ejected => " ejected") &
                  ";" & Natural'Image (Closed) & " handles closed" & LF);
   end forgetVolume;

   procedure handleDetach (sender : Process_ID; msg : Message) is
      Volume : Volume_Reference := No_Volume;
   begin
      if sender = No_Process or else sender /= Registered_Driver (DRIVER_DEVMGR)
        or else msg.tag.length /= Fs_Attachments.Detach_Words
        or else msg.words (0) /= Fs_Attachments.Device_Code (Fs_Attachments.USB_Disk_Device)
        or else msg.words (1) > Fs_Attachments.Maximum_Ordinal
      then
         sendReply (sender, REPLY_ERR, 0);
         return;
      end if;
      Volume := Volume_List.Find
        (Volumes, USB_Volume_Prefix & Ordinal_Image (Fs_Attachments.Device_Ordinal (msg.words (1))));
      if Volume /= No_Volume and then CuBit.Handles.Valid (Binding (Volumes, Volume).Endpoint) then
         if Contexts (Volume).Status = Admitted
           and then Fs_Volumes.dirtyBlocks (Contexts (Volume).Fs)
         then
            --  Pulled out with writes not yet committed: the stick keeps
            --  its dirty mark (FAT32's clean bit cleared at the first
            --  write), so its next mount is read only until it is checked.
            debugPrint ("FS Server: WARNING @" & Volume_List.Name (Volumes, Volume) &
                        " was removed without Eject while it held uncommitted writes;" &
                        " it is marked dirty. Use Eject before pulling a stick out." & LF);
         elsif Contexts (Volume).Status = Admitted then
            debugPrint ("FS Server: @" & Volume_List.Name (Volumes, Volume) &
                        " was removed without Eject (nothing was waiting to be written)." & LF);
         end if;
         forgetVolume (Volume, Volume_Removed);
      end if;
      --  Also when nothing was attached (ejected first, or a repeated detach).
      sendReply (sender, REPLY_OK, 0);
   end handleDetach;

   procedure handleEject (owner : Process_ID; pathLength, rangeBytes : Unsigned_64; options : Unsigned_32) is
      package VE renames CuBit.Volume_Ejection;
      use type VE.Step, VE.Outcome;
      pathBuffer : String (1 .. Natural (MAXIMUM_PATH_BYTES));
      Policy : VE.Open_Handle_Policy;
      Valid : Boolean;
      Answer : VE.Answer;
      selection : Path_Selection;
      reference : Volume_Reference;
      relStart : Integer;
      Last : Natural;

      procedure Answer_With (Item : VE.Answer) is
      begin
         sendReply (owner, REPLY_OK, (if VE.Well_Formed (Item) then VE.Encode (Item) else 0));
      end Answer_With;
   begin
      VE.Decode_Policy (options, Policy, Valid);
      if not Valid or else pathLength = 0 or else pathLength > MAXIMUM_PATH_BYTES
        or else pathLength > rangeBytes
      then
         sendReply (owner, REPLY_ERR, 0);
         return;
      end if;
      declare
         source : String (1 .. Natural (pathLength)) with Import, Address => curArena;
      begin
         pathBuffer (1 .. Natural (pathLength)) := source;   --  copy, then validate
      end;
      Last := Natural (pathLength);
      --  "@usb:0" or "@usb:0/": the whole volume, nothing below it.
      if Last > 1 and then pathBuffer (Last) = '/' then
         Last := Last - 1;
      end if;
      declare
         canonBuf : String (1 .. Natural (MAXIMUM_PATH_BYTES));
         canonLen : Natural := 0;
         canonOk  : Boolean := False;
      begin
         Canonicalize_Path (owner, pathBuffer (1 .. Last), canonBuf, canonLen, canonOk);
         if not canonOk or else canonLen = 0 then
            Answer_With ((Result => VE.Access_Denied, Open => 0));
            return;
         end if;
         pathBuffer (1 .. canonLen) := canonBuf (1 .. canonLen);
         Last := canonLen;
      end;
      declare
         path : String renames pathBuffer (1 .. Last);
      begin
         if path (path'First) /= '@' or else Fs_Path_Checks.Has_Traversal (path) then
            sendReply (owner, REPLY_ERR, 0);
            return;
         elsif not checkAccess (owner, path, ACL_WRITE) then
            Answer_With ((Result => VE.Access_Denied, Open => 0));
            return;
         end if;
         Select_Path (Volumes, path, selection, reference, relStart);
         if selection /= Known_Volume or else relStart <= path'Last then
            Answer_With ((Result => (if selection = Known_Volume then VE.Not_Removable else VE.Not_Attached),
                          Open => 0));
            return;
         end if;
      end;
      declare
         Volume : constant Volume_Index := Volume_Index (reference);
         Context : Volume_Context renames Contexts (Volume);
         Plan : VE.Step;
         status : Ext2.Flush_Status := Ext2.Flush_Complete;
         Flushed : Boolean := True;
      begin
         --  Every client's buffered writes first: what was written through
         --  a closed handle must reach the stick too.
         for q in clientQueues'Range loop
            if clientQueues (q).owner /= No_Process then
               harvestOwner (q);
            end if;
         end loop;
         Plan := VE.Plan
           (Attached  => CuBit.Handles.Valid (Binding (Volumes, Volume).Endpoint),
            Removable => Removable (Volume) and then Volume /= System_Volume (Volumes),
            Open      => VE.Open_Count (Open_On (Volume)),
            Policy    => Policy);
         case Plan is
            when VE.Refuse_Not_Attached =>
               Answer_With ((Result => VE.Not_Attached, Open => 0));
               return;
            when VE.Refuse_Not_Removable =>
               Answer_With ((Result => VE.Not_Removable, Open => 0));
               return;
            when VE.Refuse_Open =>
               Answer_With ((Result => VE.Open_Handles, Open => VE.Open_Count (Open_On (Volume))));
               return;
            when VE.Close_Then_Flush =>
               --  Each handle's own buffered writes go first (its release
               --  recalls its delegation), then it is closed.
               for slot in files'Range loop
                  if files (slot).active and then files (slot).volume = Volume
                    and then files (slot).filesystemKind = EXT2_FILESYSTEM
                  then
                     closeForGone (slot, Volume_Ejected);
                  end if;
               end loop;
            when VE.Flush_Only =>
               null;
         end case;
         if Context.Status = Admitted
           and then not Fs_Volumes.Quarantined (Context.Fs)
           and then not CuBit.Block_Devices.Is_Read_Only (Fs_Volumes.Session (Context.Fs).description)
         then
            --  Committed and marked clean (FAT32: the clean bit, then
            --  SYNCHRONIZE CACHE; ext3: the journal emptied), as at stop.
            Fs_Volumes.Detach (Context.Fs, status);
            Flushed := status = Ext2.Flush_Complete;
         end if;
         Answer := VE.After_Flush (Flushed);
         if Flushed then
            forgetVolume (Volume, Volume_Ejected);
         else
            debugPrint ("FS Server: eject of @" & Volume_List.Name (Volumes, Volume) &
                        " refused: its writes could not be committed (" &
                        Ext2.Flush_Status'Image (status) & ")" & LF);
         end if;
         Answer_With (Answer);
      end;
   end handleEject;

   package VD renames CuBit.Volume_Descriptions;
   use type VD.Volume_Kind;
   pragma Compile_Time_Error
     (VD.Record_Bytes /= FQ.Volume_Description_Bytes, "Volume.Description.V1 size");

   procedure handleDescribeVolume
     (owner : Process_ID; handleWord, pathLength, rangeBytes : Unsigned_64)
   is
      pathBuffer : String (1 .. Natural (MAXIMUM_PATH_BYTES));
      selection : Path_Selection;
      reference : Volume_Reference := No_Volume;
      relStart : Integer;
      item : VD.Description;
      bytes : VD.Record_Image;

      procedure setName (name : String) is
      begin
         item.Length := Natural'Min (name'Length, VD.Maximum_Name_Bytes);
         for i in 1 .. item.Length loop
            item.Name (i) := Character'Pos (name (name'First + i - 1));
         end loop;
      end setName;
   begin
      if rangeBytes < VD.Record_Bytes then
         sendReply (owner, REPLY_ERR, 0);
         return;
      end if;

      if handleWord /= 0 and then pathLength = 0 then
         declare
            slot : Integer := resolveHandle (handleWord, owner, FILE_OBJECT);
         begin
            if slot < 0 then
               slot := resolveHandle (handleWord, owner, DIRECTORY_OBJECT);
            end if;
            if slot < 0 then
               refuseHandle (owner, handleWord, REPLY_WRONG_OBJECT_TYPE);
               return;
            end if;
            case files (slot).filesystemKind is
               when EXT2_FILESYSTEM =>
                  selection := Known_Volume;
                  reference := Volume_Reference (files (slot).volume);
               when CPIO_ARCHIVE =>
                  selection := Boot_Archive;
               when ISO_FILESYSTEM =>
                  selection := Optical_Volume;
               when NINEP_FILESYSTEM =>
                  selection := Host_Share_Volume;
            end case;
         end;
      else
         if pathLength = 0 or else pathLength > MAXIMUM_PATH_BYTES or else pathLength > rangeBytes then
            sendReply (owner, REPLY_ERR, 0);
            return;
         end if;
         declare
            source : String (1 .. Natural (pathLength)) with Import, Address => curArena;
         begin
            pathBuffer (1 .. Natural (pathLength)) := source;   --  copy, then validate
         end;
         declare
            canonBuf : String (1 .. Natural (MAXIMUM_PATH_BYTES));
            canonLen : Natural := 0;
            canonOk  : Boolean := False;
         begin
            Canonicalize_Path
              (owner, pathBuffer (1 .. Natural (pathLength)), canonBuf, canonLen, canonOk);
            if not canonOk or else canonLen = 0 then
               sendReply (owner, REPLY_ACCESS_DENIED, 0);
               return;
            end if;
            declare
               path : String renames canonBuf (1 .. canonLen);
            begin
               if Fs_Path_Checks.Has_Traversal (path) then
                  sendReply (owner, REPLY_ERR, 0);
                  return;
               elsif not checkAccess (owner, path, ACL_READ) then
                  sendReply (owner, REPLY_ACCESS_DENIED, 0);
                  return;
               end if;
               Select_Path (Volumes, path, selection, reference, relStart);
            end;
         end;
      end if;
      if selection = Unqualified then
         reference := Default_Write_Volume;
         selection := (if reference = No_Volume then Unknown_Volume else Known_Volume);
      end if;
      case selection is
         when Known_Volume =>
            declare
               volume : constant Volume_Index := Volume_Index (reference);
               admission : Admission_Result;
            begin
               ensureVolume (volume, admission);
               if admission /= Admitted then
                  sendReply (owner, Labels.Admission_Label (admission), 0);
                  return;
               end if;
               declare
                  fs : Fs_Volumes.Store renames Contexts (volume).Fs;
                  device : constant CuBit.Block_Devices.Device_Session := Fs_Volumes.Session (fs);
               begin
                  case fs.Format is
                     when Fs_Volumes.Ext_Format =>
                        declare
                           free : constant Unsigned_64 := Unsigned_64 (fs.Ext.sb.freeBlocks);
                           total : constant Unsigned_64 := Unsigned_64 (fs.Ext.sb.blockCount);
                        begin
                           item.Kind := (if (fs.Ext.sb.compatibleFeatures and Ext2_Support.Compat_Has_Journal) /= 0
                                         then VD.Ext3 else VD.Ext2);
                           item.Flags :=
                             (if fs.Ext.writeQuarantined or else
                                 CuBit.Block_Devices.Is_Read_Only (device.description)
                              then VD.Read_Only else 0) +
                             (if fs.Ext.journal.Active and then item.Kind = VD.Ext3 then VD.Journaled else 0) +
                             (if CuBit.Block_Devices.Can_Persist (device.description)
                              then VD.Durable_Flush else 0);
                           item.Block := VD.Block_Size'Max (VD.Smallest_Block,
                                           VD.Block_Size'Min (VD.Largest_Block, fs.Ext.blkSize));
                           item.Total_Blocks := total;
                           item.Free_Blocks := Unsigned_64'Min (free, total);
                           item.Releasing_Blocks :=
                             Unsigned_64'Min (Unsigned_64 (fs.Ext.pendingCount), total - item.Free_Blocks);
                           item.Total_Inodes := Unsigned_64 (fs.Ext.sb.inodeCount);
                           item.Free_Inodes :=
                             Unsigned_64'Min (Unsigned_64 (fs.Ext.sb.freeInodes), item.Total_Inodes);
                        end;
                     when Fs_Volumes.Fat32_Format =>
                        --  Clusters as blocks; FAT has no inodes (none reported).
                        item.Kind := VD.FAT32;
                        item.Flags :=
                          (if Fat32.Read_Only (fs.Fat) or else Fat32.Quarantined (fs.Fat)
                              or else CuBit.Block_Devices.Is_Read_Only (device.description)
                           then VD.Read_Only else 0) +
                          (if CuBit.Block_Devices.Can_Persist (device.description)
                           then VD.Durable_Flush else 0);
                        item.Block := VD.Block_Size'Max (VD.Smallest_Block,
                                        VD.Block_Size'Min (VD.Largest_Block, Fat32.Cluster_Bytes (fs.Fat)));
                        item.Total_Blocks := Fat32.Total_Clusters (fs.Fat);
                        item.Free_Blocks := Unsigned_64'Min (Fat32.Free_Clusters (fs.Fat), item.Total_Blocks);
                  end case;
                  setName (Volume_List.Name (Volumes, volume));
               end;
            end;
         when Boot_Archive =>
            if not cpioOk then
               sendReply (owner, REPLY_NOT_FOUND, 0);
               return;
            end if;
            item := (Kind => VD.Boot_Archive, Flags => VD.Read_Only, Block => VD.Smallest_Block,
                     Total_Blocks => (cpioArchive.size + VD.Smallest_Block - 1) / VD.Smallest_Block,
                     others => <>);
            setName (Volume_List.Boot_Archive_Name);
         when Optical_Volume =>
            declare
               blocks : Unsigned_64;
               mounted : Boolean;
            begin
               ISO9660.Describe (blocks, mounted);
               if not mounted then
                  sendReply (owner, REPLY_NOT_FOUND, 0);
                  return;
               end if;
               item := (Kind => VD.ISO_9660, Flags => VD.Read_Only,
                        Block => ISO_Records.Block_Bytes, Total_Blocks => blocks, others => <>);
               setName (Volume_List.Optical_Name);
            end;
         when Host_Share_Volume =>
            declare
               info    : CuBit.Host_Share_Protocol.Share_Info_Record;
               mounted : Boolean;
               isRO    : Boolean;
            begin
               NineP_Host.Describe (info, mounted);
               if not mounted then
                  sendReply (owner, REPLY_NOT_FOUND, 0);
                  return;
               end if;
               isRO := (info.Flags and CuBit.Host_Share_Protocol.Flag_Read_Only) /= 0;
               item := (Kind         => VD.VirtIO_9P,
                        Flags        => (if isRO then VD.Read_Only else 0),
                        Block        => VD.Block_Size'Max (VD.Smallest_Block,
                                          VD.Block_Size'Min (VD.Largest_Block, info.Block_Size)),
                        Total_Blocks => info.Total_Blocks,
                        Free_Blocks  => (if isRO then 0 else Unsigned_64'Min (info.Free_Blocks, info.Total_Blocks)),
                        Total_Inodes => info.Total_Inodes,
                        Free_Inodes  => (if isRO then 0 else Unsigned_64'Min (info.Free_Inodes, info.Total_Inodes)),
                        others       => <>);
               setName (Volume_List.Host_Share_Name);
            end;
         when Unqualified | Unknown_Volume | Invalid_Path =>
            sendReply (owner, REPLY_NOT_FOUND, 0);
            return;
      end case;
      if not VD.Valid (item) then
         sendReply (owner, REPLY_ERR, 0);
         return;
      end if;
      VD.Encode (item, bytes);
      declare
         target : VD.Record_Image with Import, Address => curArena;
      begin
         target := bytes;
      end;
      sendReply (owner, REPLY_OK, VD.Record_Bytes);
   end handleDescribeVolume;

   --  Scratch wire buffer for handleListPlaces (single-threaded server loop).
   listPlacesWire : CuBit.File_Access.Wire_Bytes
     (1 .. CuBit.File_Access.Maximum_Entries * CuBit.File_Access.Wire_Entry_Bytes);

   procedure handleListPlaces (owner : Process_ID; rangeBytes : Unsigned_64) is
      package FA renames CuBit.File_Access;
      package FP renames CuBit.Filesystem_Places;
      scopeCount : Natural;
      --  Every registered volume, @system, @boot, @cd:0, and @vmhost.
      FIXED_STORES : constant := 4;
      present : FP.Root_Table (1 .. Natural (Count (Volumes)) + FIXED_STORES);
      used : Natural := 0;
      needed : Natural;
      systemAdmitted : Boolean := False;

      procedure add (name : String) is
      begin
         if name'Length in FP.Volume_Name_Length and then used < present'Last then
            used := used + 1;
            present (used) := FP.Make_Root (name);
         end if;
      end add;
   begin
      scopesOf (owner, listPlacesWire, scopeCount);
      for v in 1 .. Count (Volumes) loop
         if CuBit.Handles.Valid (Binding (Volumes, v).Endpoint) then
            declare
               admission : Admission_Result;
            begin
               ensureVolume (v, admission);
               if admission = Admitted then
                  add (Volume_List.Name (Volumes, v));
                  if v = Volume_List.System_Volume (Volumes) then
                     systemAdmitted := True;
                  end if;
               end if;
            end;
         end if;
      end loop;
      if systemAdmitted then
         add (Volume_List.System_Name);
      end if;
      if cpioOk then
         add (Volume_List.Boot_Archive_Name);
      end if;
      declare
         blocks : Unsigned_64;
         mounted : Boolean;
      begin
         ISO9660.Describe (blocks, mounted);
         if mounted then
            add (Volume_List.Optical_Name);
         end if;
      end;
      if NineP_Host.Present then
         add (Volume_List.Host_Share_Name);
      end if;
      needed := FP.Count_Places (listPlacesWire, scopeCount, present (1 .. used));
      if Unsigned_64 (needed) * FA.Wire_Entry_Bytes > rangeBytes then
         sendReply (owner, REPLY_NO_SPACE, Unsigned_64 (needed));
         return;
      end if;
      declare
         target : FP.Place_Bytes (1 .. needed * FA.Wire_Entry_Bytes)
           with Import, Address => curArena;
         written : Natural;
      begin
         FP.Select_Places (listPlacesWire, scopeCount, present (1 .. used), target, written);
         sendReply (owner, REPLY_OK, Unsigned_64 (written));
      end;
   end handleListPlaces;

   procedure commitTick is
      status : Ext2.Flush_Status;
   begin
      for q in clientQueues'Range loop
         if clientQueues (q).owner /= No_Process then
            harvestOwner (q);
         end if;
      end loop;
      for slot in files'Range loop
         if files (slot).active and then files (slot).objectKind = FILE_OBJECT then
            reportModified (slot);
         end if;
      end loop;
      settleWatches;
      for V in Contexts'Range loop
         if Contexts (V).Status = Admitted and then Fs_Volumes.dirtyBlocks (Contexts (V).Fs) then
            Fs_Volumes.Flush (Contexts (V).Fs, status);
            if status /= Ext2.Flush_Complete then
               debugPrint ("FS: periodic commit failed" & LF);
            end if;
         end if;
      end loop;
   end commitTick;

   --  Volumes a stop committed and detached: never written or reported
   --  again by a later one (the storage stage, then the service's Stop).
   Detached : array (Volume_Index) of Boolean := [others => False];

   --  Every client's buffered writes, then each admitted writable volume
   --  not yet detached, committed and detached.
   procedure commitForStop (Committed, Failed, Passed : out Natural) is
      status : Ext2.Flush_Status;
   begin
      Committed := 0;
      Failed := 0;
      Passed := 0;
      for q in clientQueues'Range loop
         if clientQueues (q).owner /= No_Process then
            harvestOwner (q);
         end if;
      end loop;
      for slot in files'Range loop
         if files (slot).active and then files (slot).objectKind = FILE_OBJECT then
            reportModified (slot);
         end if;
      end loop;
      settleWatches;
      for V in 1 .. Volume_List.Count (Volumes) loop
         if Contexts (V).Status = Admitted and then not Detached (V) then
            declare
               fs : Fs_Volumes.Store renames Contexts (V).Fs;
               Name : constant String := Volume_List.Name (Volumes, V);
            begin
               if Fs_Volumes.Quarantined (fs)
                 or else CuBit.Block_Devices.Is_Read_Only (Fs_Volumes.Session (fs).description)
                 or else not CuBit.Block_Devices.Can_Persist (Fs_Volumes.Session (fs).description)
               then
                  --  Nothing it holds can be made durable here.
                  Passed := Passed + 1;
                  debugPrint ("FS: stop: " & Name & " passed over (read-only or volatile)" & LF);
               else
                  Fs_Volumes.Detach (fs, status);
                  if status = Ext2.Flush_Complete then
                     Committed := Committed + 1;
                     --  Detached: nothing more is written to it.
                     Fs_Volumes.Retire (fs);
                     Detached (V) := True;
                     debugPrint ("FS: stop: " & Name & " committed and detached" &
                                 (if fs.Format = Fs_Volumes.Fat32_Format then " (FAT32 marked clean)"
                                  elsif (fs.Ext.sb.compatibleFeatures and Ext2_Support.Compat_Has_Journal) /= 0
                                  then " (journal empty, needs_recovery clear)" else "") & LF);
                  else
                     Failed := Failed + 1;
                     debugPrint ("FS: stop: " & Name & " commit FAILED (" &
                                 Ext2.Flush_Status'Image (status) & "); its journal replays at the next boot" &
                                 LF);
                  end if;
               end if;
            end;
         end if;
      end loop;
   end commitForStop;

   procedure handleStorageStop (sender : Process_ID; msg : Message) is
      package STP renames CuBit.System_Stops;
      Committed, Failed, Passed : Natural := 0;
      Outcome : STP.Storage_Outcome := STP.Storage_Refused;
      Answer : Message := NULL_MESSAGE;
      Ignore : Unsigned_64;
   begin
      if sender /= No_Process and then sender = Registered_Driver (DRIVER_PROCMGR)
        and then msg.tag.length = STP.Storage_Request_Words
        and then msg.words (STP.Request_Word) /= 0
      then
         commitForStop (Committed, Failed, Passed);
         Outcome := (if Failed > 0 then STP.Partly_Committed
                     elsif Committed = 0 then STP.Nothing_Written
                     else STP.Committed);
         debugPrint ("FS: stop: storage " & STP.Name (Outcome) & ":" & Natural'Image (Committed) &
                     " committed," & Natural'Image (Failed) & " failed," & Natural'Image (Passed) &
                     " passed over" & LF);
      else
         debugPrint ("FS: stop refused (not procmgr, or malformed)" & LF);
      end if;
      Answer.tag := (label => STP.Storage_Operation, length => STP.Storage_Reply_Words,
                     protocol => 0, ipc => <>, reserved => 0);
      Answer.words (STP.Reply_Request_Word) := msg.words (STP.Request_Word);
      Answer.words (STP.Storage_Status_Word) := STP.Storage_Outcome'Enum_Rep (Outcome);
      Answer.words (STP.Volumes_Word) := STP.Counts_Word (Committed, Failed, Passed, 0);
      --  ABI-002: these lines reach logstore before procmgr hears the
      --  outcome, so its lines (and the console mirror) follow them.
      CuBit.Console_Route.Flush;
      Ignore := reply (sender, Answer);
   end handleStorageStop;

   procedure commitOnStop is
      Committed, Failed, Passed : Natural;
   begin
      commitForStop (Committed, Failed, Passed);
      if Committed + Failed + Passed > 0 then
         debugPrint ("FS: Stop: storage committed on the way out:" & Natural'Image (Committed) &
                     " committed," & Natural'Image (Failed) & " failed," & Natural'Image (Passed) &
                     " passed over" & LF);
      end if;
   end commitOnStop;

end Fs_Server.Storage;
