------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Isolated ext2/ext3/jbd2 volume-backend service (extfs.svc) built on the
--  generic CuBit.Foundation.Filesystem framework.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with System.Storage_Elements; use System.Storage_Elements;

with CuBit.Block_Devices;
with CuBit.Filesystems; use CuBit.Filesystems;
with CuBit.Foundation;
with CuBit.Foundation.Filesystem;
with CuBit.Handles;
with CuBit.Memory_Loans;
with CuBit.Volume_Backend_Protocol;
with Ext2;
with Ext2_Support;
with Extfs_Reply_Labels;
with Extfs_State; use Extfs_State;
with Startup;
with Volume_Admission;

procedure main is
   package F      renames CuBit.Foundation;
   package Labels renames Extfs_Reply_Labels;
   package VBP    renames CuBit.Volume_Backend_Protocol;

   use type VBP.Backend_Kind;
   use type Ext2.Read_Status, Ext2.Write_Status, Ext2.Directory_Lookup_Status,
            Ext2.Directory_Read_Status, Ext2.Truncate_Status, Ext2.Remove_Status,
            Ext2.Rename_Status, Ext2.Flush_Status;
   use type Volume_Admission.Admission_Result;
   use type Ext2_Support.File_Admission;

   function Mount_Kind_Of (Fs : Ext2.Filesystem) return VBP.Backend_Kind is
     (if (Fs.sb.compatibleFeatures and Ext2_Support.Compat_Has_Journal) /= 0
      then VBP.Backend_Ext3
      else VBP.Backend_Ext2);

   function Mount_Flags_Of (Fs : Ext2.Filesystem) return Unsigned_32 is
      Flags : Unsigned_32 := 0;
   begin
      if Fs.writeQuarantined
        or else CuBit.Block_Devices.Is_Read_Only (Fs.device.description)
      then
         Flags := Flags or VBP.Flag_Read_Only;
      end if;
      if Fs.journal.Active and then Mount_Kind_Of (Fs) = VBP.Backend_Ext3 then
         Flags := Flags or VBP.Flag_Journaled;
      end if;
      if CuBit.Block_Devices.Can_Persist (Fs.device.description) then
         Flags := Flags or VBP.Flag_Durable_Flush;
      end if;
      return Flags;
   end Mount_Flags_Of;

   function Inode_To_Attr
     (Inode_Num : Unsigned_32;
      Ino       : Ext2.Inode) return VBP.Object_Attr_Record
   is
      Kind      : VBP.Object_Kind := VBP.Kind_Regular;
      Obj_Flags : Unsigned_32 := 0;
      T         : constant Unsigned_8 := Ext2.inodeType (Ino);
   begin
      if T = Ext2.INODE_DIRECTORY then
         Kind := VBP.Kind_Directory;
      elsif T = Ext2.INODE_SYMBOLIC_LINK then
         Kind := VBP.Kind_Symlink;
      else
         Kind := VBP.Kind_Regular;
         if Ext2_Support.Check_File (Ino, Unlinked_Allowed => True) /=
            Ext2_Support.File_Allowed
         then
            Obj_Flags := Obj_Flags or VBP.Object_Flag_Unsupported_Metadata;
         end if;
      end if;
      if Ino.modifiedTime = 0 then
         Obj_Flags := Obj_Flags or VBP.Object_Flag_No_Times;
      end if;
      return
        (Object_ID    => VBP.Volume_Object_ID (Inode_Num),
         Size_Bytes   => Ext2.fileSize (Ino),
         Modified_Sec => Unsigned_64 (Ino.modifiedTime),
         Changed_Sec  => Unsigned_64 (Ino.creationTime),
         Accessed_Sec => Unsigned_64 (Ino.accessedTime),
         Generation   => Ino.generationNumber,
         Mode         => Unsigned_32 (Ino.typeAndPermissions),
         Nlink        => Unsigned_32 (Ino.numHardLinks),
         Uid          => Unsigned_32 (Ino.uid),
         Gid          => Unsigned_32 (Ino.gid),
         Object_Flags => Obj_Flags,
         Kind         => Kind,
         Reserved     => 0);
   end Inode_To_Attr;

   procedure Mount_Volume
     (Slot          : Mount_Slot;
      Endpoint      : CuBit.Handles.Endpoint;
      Volume_Key    : Unsigned_64;
      Loan          : CuBit.Memory_Loans.Buffer;
      Buffer        : System.Address;
      Buffer_Bytes  : Unsigned_32;
      Window_First  : Unsigned_64;
      Window_Blocks : Unsigned_64;
      Root_Object   : out VBP.Volume_Object_ID;
      Kind          : out VBP.Backend_Kind;
      Flags         : out Unsigned_32;
      Block_Size    : out Unsigned_32;
      Result        : out Volume_Admission.Admission_Result)
   is
   begin
      Root_Object := VBP.No_Object;
      Kind        := VBP.Backend_Ext2;
      Flags       := 0;
      Block_Size  := 4_096;
      Ext2.initBlockDevice
        (fs         => Volumes (Slot),
         endpoint   => Endpoint,
         volume     => Volume_Key,
         loan       => Loan,
         grantBuf   => Buffer,
         grantBytes => Buffer_Bytes,
         window     => (First => Window_First, Blocks => Window_Blocks),
         result     => Result);
      if Result = Volume_Admission.Admitted then
         Root_Object := VBP.Volume_Object_ID (Ext2.ROOT_INODE);
         Kind        := Mount_Kind_Of (Volumes (Slot));
         Flags       := Mount_Flags_Of (Volumes (Slot));
         Block_Size  := Volumes (Slot).blkSize;
      end if;
   end Mount_Volume;

   procedure Flush_Volume
     (Slot        : Mount_Slot;
      Detach      : Boolean;
      Dirty_After : out Boolean;
      Reply_Label : out Unsigned_32)
   is
      Status : Ext2.Flush_Status := Ext2.Flush_Complete;
   begin
      if Detach then
         Ext2.Detach (Volumes (Slot), Status);
         if Status = Ext2.Flush_Complete then
            Volumes (Slot).writeQuarantined := True;
         end if;
      else
         Ext2.Flush (Volumes (Slot), Status);
      end if;
      Dirty_After := Ext2.dirtyBlocks (Volumes (Slot));
      Reply_Label := Labels.Flush_Label (Status);
   end Flush_Volume;

   procedure Retire_Volume (Slot : Mount_Slot) is
   begin
      Volumes (Slot).writeQuarantined := True;
      Volumes (Slot) := (others => <>);
   end Retire_Volume;

   function Is_Dirty (Slot : Mount_Slot) return Boolean is
     (Ext2.dirtyBlocks (Volumes (Slot)));

   function Should_Flush_On_Quiesce (Slot : Mount_Slot) return Boolean is
     (not Volumes (Slot).writeQuarantined
      and then not CuBit.Block_Devices.Is_Read_Only (Volumes (Slot).device.description)
      and then CuBit.Block_Devices.Can_Persist (Volumes (Slot).device.description));

   procedure Rebind_Volume
     (Slot         : Mount_Slot;
      Endpoint     : CuBit.Handles.Endpoint;
      Loan         : CuBit.Memory_Loans.Buffer;
      Buffer       : System.Address;
      Buffer_Bytes : Unsigned_32;
      OK           : out Boolean)
   is
   begin
      Ext2.Rebind_Session
        (fs         => Volumes (Slot),
         endpoint   => Endpoint,
         loan       => Loan,
         grantBuf   => Buffer,
         grantBytes => Buffer_Bytes,
         ok         => OK);
   end Rebind_Volume;

   procedure Stat_Volume
     (Slot : Mount_Slot;
      Stat : out VBP.Volume_Stat_Record)
   is
      Fs    : Ext2.Filesystem renames Volumes (Slot);
      Total : constant Unsigned_64 := Unsigned_64 (Fs.sb.blockCount);
      Free  : constant Unsigned_64 := Unsigned_64'Min (Unsigned_64 (Fs.sb.freeBlocks), Total);
   begin
      Stat :=
        (Kind             => Mount_Kind_Of (Fs),
         Flags            => Mount_Flags_Of (Fs),
         Block_Size       => Fs.blkSize,
         Dirty_Flag       => (if Ext2.dirtyBlocks (Fs) then 1 else 0),
         Total_Blocks     => Total,
         Free_Blocks      => Free,
         Releasing_Blocks => Unsigned_64'Min (Unsigned_64 (Fs.pendingCount), Total - Free),
         Total_Inodes     => Unsigned_64 (Fs.sb.inodeCount),
         Free_Inodes      => Unsigned_64'Min (Unsigned_64 (Fs.sb.freeInodes),
                                              Unsigned_64 (Fs.sb.inodeCount)),
         Reserved         => 0);
   end Stat_Volume;

   procedure Lookup_Path
     (Slot        : Mount_Slot;
      Path        : String;
      Attr        : out VBP.Object_Attr_Record;
      Reply_Label : out Unsigned_32)
   is
      Ino_Num : Unsigned_32 := 0;
      L_St    : Ext2.Directory_Lookup_Status;
      R_St    : Ext2.Read_Status;
      Ino     : Ext2.Inode;
   begin
      Attr := VBP.Null_Object_Attr;
      Ext2.resolvePath (Volumes (Slot), Path, Ino_Num, L_St);
      if L_St /= Ext2.Lookup_Found then
         Reply_Label := Labels.Lookup_Label (L_St);
         return;
      end if;
      Ext2.readInode (Volumes (Slot), Ino_Num, Ino, R_St);
      if R_St /= Ext2.Read_Complete then
         Reply_Label := Labels.Read_Label (R_St);
         return;
      end if;
      Attr        := Inode_To_Attr (Ino_Num, Ino);
      Reply_Label := REPLY_OK;
   end Lookup_Path;

   procedure Lookup_Child
     (Slot        : Mount_Slot;
      Dir_Object  : VBP.Volume_Object_ID;
      Name        : String;
      Attr        : out VBP.Object_Attr_Record;
      Reply_Label : out Unsigned_32)
   is
      Dir_Ino   : Ext2.Inode;
      Child_Ino : Ext2.Inode;
      Child_Num : Unsigned_32 := 0;
      R_St      : Ext2.Read_Status;
      L_St      : Ext2.Directory_Lookup_Status;
   begin
      Attr := VBP.Null_Object_Attr;
      if Unsigned_64 (Dir_Object) > Unsigned_64 (Unsigned_32'Last) then
         Reply_Label := REPLY_ERR;
         return;
      end if;
      Ext2.readInode (Volumes (Slot), Unsigned_32 (Dir_Object), Dir_Ino, R_St);
      if R_St /= Ext2.Read_Complete then
         Reply_Label := Labels.Read_Label (R_St);
         return;
      elsif Ext2.inodeType (Dir_Ino) /= Ext2.INODE_DIRECTORY then
         Reply_Label := REPLY_WRONG_OBJECT_TYPE;
         return;
      end if;
      Ext2.lookupInDir (Volumes (Slot), Dir_Ino, Name, Child_Num, L_St);
      if L_St /= Ext2.Lookup_Found then
         Reply_Label := Labels.Lookup_Label (L_St);
         return;
      end if;
      Ext2.readInode (Volumes (Slot), Child_Num, Child_Ino, R_St);
      if R_St /= Ext2.Read_Complete then
         Reply_Label := Labels.Read_Label (R_St);
         return;
      end if;
      Attr        := Inode_To_Attr (Child_Num, Child_Ino);
      Reply_Label := REPLY_OK;
   end Lookup_Child;

   procedure Stat_Object
     (Slot        : Mount_Slot;
      Object_ID   : VBP.Volume_Object_ID;
      Attr        : out VBP.Object_Attr_Record;
      Reply_Label : out Unsigned_32)
   is
      Ino  : Ext2.Inode;
      R_St : Ext2.Read_Status;
   begin
      Attr := VBP.Null_Object_Attr;
      if Unsigned_64 (Object_ID) > Unsigned_64 (Unsigned_32'Last) then
         Reply_Label := REPLY_ERR;
         return;
      end if;
      Ext2.readInode (Volumes (Slot), Unsigned_32 (Object_ID), Ino, R_St);
      if R_St /= Ext2.Read_Complete then
         Reply_Label := Labels.Read_Label (R_St);
         return;
      end if;
      Attr        := Inode_To_Attr (Unsigned_32 (Object_ID), Ino);
      Reply_Label := REPLY_OK;
   end Stat_Object;

   procedure Read_Dir
     (Slot         : Mount_Slot;
      Dir_Object   : VBP.Volume_Object_ID;
      Cursor       : Unsigned_64;
      Want_Stat    : Boolean;
      Out_Addr     : System.Address;
      Out_Capacity : Unsigned_64;
      Entry_Count  : out Natural;
      Next_Cursor  : out Unsigned_64;
      At_End       : out Boolean;
      Reply_Label  : out Unsigned_32)
   is
      Dir_Ino : Ext2.Inode;
      R_St    : Ext2.Read_Status;
      Dir_St  : Ext2.Directory_Read_Status;
   begin
      Entry_Count := 0;
      Next_Cursor := 0;
      At_End      := False;
      if Unsigned_64 (Dir_Object) > Unsigned_64 (Unsigned_32'Last) then
         Reply_Label := REPLY_ERR;
         return;
      end if;
      Ext2.readInode (Volumes (Slot), Unsigned_32 (Dir_Object), Dir_Ino, R_St);
      if R_St /= Ext2.Read_Complete then
         Reply_Label := Labels.Read_Label (R_St);
         return;
      elsif Ext2.inodeType (Dir_Ino) /= Ext2.INODE_DIRECTORY then
         Reply_Label := REPLY_WRONG_OBJECT_TYPE;
         return;
      end if;
      Ext2.readDirectoryPage
        (Volumes (Slot), Dir_Ino, Cursor, Dir_Records, Entry_Count, Next_Cursor, Dir_St);
      if Dir_St not in Ext2.Directory_Page_Complete | Ext2.Directory_End then
         Reply_Label := Labels.Directory_Read_Label (Dir_St);
         return;
      end if;
      if Unsigned_64 (Entry_Count) * Unsigned_64 (VBP.Backend_Dir_Entry_Bytes) > Out_Capacity then
         Reply_Label := REPLY_NO_SPACE;
         return;
      end if;
      for I in 0 .. Entry_Count - 1 loop
         declare
            Src : Ext2.Listed_Record renames Dir_Records (I);
            Ent : VBP.Backend_Dir_Entry :=
              (Object_ID   => VBP.Volume_Object_ID (Src.inode),
               Next_Cursor => Next_Cursor,
               Kind        => Src.kind,
               Has_Stat    => 0,
               Name_Len    => Src.length,
               others      => <>);
            Ino : Ext2.Inode;
            St  : Ext2.Read_Status;
            Enc : VBP.Dir_Entry_Bytes_Array;
            --  SEC-025: own write into service-owned ring arena or mapped output loan.
            Dst : VBP.Dir_Entry_Bytes_Array
              with Import,
                   Address => Out_Addr + Storage_Offset (I * VBP.Backend_Dir_Entry_Bytes);
         begin
            for K in 1 .. Src.length loop
               Ent.Name (K) := Src.name (K);
            end loop;
            if Want_Stat then
               Ext2.readInode (Volumes (Slot), Src.inode, Ino, St);
               if St = Ext2.Read_Complete then
                  Ent.Size_Bytes   := Ext2.fileSize (Ino);
                  Ent.Modified_Sec := Unsigned_64 (Ino.modifiedTime);
                  Ent.Changed_Sec  := Unsigned_64 (Ino.creationTime);
                  Ent.Accessed_Sec := Unsigned_64 (Ino.accessedTime);
                  Ent.Mode         := Unsigned_32 (Ino.typeAndPermissions);
                  Ent.Nlink        := Unsigned_32 (Ino.numHardLinks);
                  Ent.Uid          := Unsigned_32 (Ino.uid);
                  Ent.Gid          := Unsigned_32 (Ino.gid);
                  Ent.Has_Stat     := 1;
               end if;
            end if;
            VBP.Encode_Dir_Entry (Ent, Enc);
            Dst := Enc;
         end;
      end loop;
      At_End      := (Dir_St = Ext2.Directory_End);
      Reply_Label := REPLY_OK;
   end Read_Dir;

   procedure Read_Dir_Pages
     (Slot            : Mount_Slot;
      Dir_Object      : VBP.Volume_Object_ID;
      Object_Prefix   : Unsigned_64;
      Resume_Prefix   : Unsigned_64;
      Namespace_Stamp : Unsigned_64;
      Cursor          : in out Unsigned_64;
      Out_Addr        : System.Address;
      Max_Pages       : Positive;
      Filled          : in out Natural;
      At_End          : in out Boolean;
      Supported       : in out Boolean;
      Reply_Label     : in out Unsigned_32)
   is
      Dir_Ino   : Ext2.Inode;
      R_St      : Ext2.Read_Status;
      Dir_St    : Ext2.Directory_Read_Status;
      Used_Fast : Boolean := False;
   begin
      Filled      := 0;
      At_End      := False;
      Supported   := False;
      Reply_Label := REPLY_UNSUPPORTED_OBJECT;
      if Unsigned_64 (Dir_Object) > Unsigned_64 (Unsigned_32'Last) then
         Reply_Label := REPLY_ERR;
         return;
      end if;
      Ext2.readInode (Volumes (Slot), Unsigned_32 (Dir_Object), Dir_Ino, R_St);
      if R_St /= Ext2.Read_Complete then
         Supported   := True;
         Reply_Label := Labels.Read_Label (R_St);
         return;
      elsif Ext2.inodeType (Dir_Ino) /= Ext2.INODE_DIRECTORY then
         Supported   := True;
         Reply_Label := REPLY_WRONG_OBJECT_TYPE;
         return;
      end if;
      Ext2.Read_Directory_Batch
        (Fs              => Volumes (Slot),
         Dir_Ino         => Dir_Ino,
         Object_Prefix   => Object_Prefix,
         Resume_Prefix   => Resume_Prefix,
         Namespace_Stamp => Namespace_Stamp,
         Cursor          => Cursor,
         Target          => Out_Addr,
         Max_Pages       => Max_Pages,
         Filled          => Filled,
         Ended           => At_End,
         Used_Fast       => Used_Fast,
         Status          => Dir_St);
      if not Used_Fast then
         Supported   := False;
         Reply_Label := REPLY_UNSUPPORTED_OBJECT;
         return;
      end if;
      Supported   := True;
      Reply_Label := Labels.Directory_Read_Label (Dir_St);
   end Read_Dir_Pages;

   procedure Read_Data
     (Slot        : Mount_Slot;
      Object_ID   : VBP.Volume_Object_ID;
      Offset      : Unsigned_64;
      Destination : System.Address;
      Count       : Unsigned_64;
      Bytes_Read  : out Unsigned_64;
      Reply_Label : out Unsigned_32)
   is
      Ino  : Ext2.Inode;
      R_St : Ext2.Read_Status;
   begin
      Bytes_Read := 0;
      if Unsigned_64 (Object_ID) > Unsigned_64 (Unsigned_32'Last) then
         Reply_Label := REPLY_ERR;
         return;
      end if;
      Ext2.readInode (Volumes (Slot), Unsigned_32 (Object_ID), Ino, R_St);
      if R_St /= Ext2.Read_Complete then
         Reply_Label := Labels.Read_Label (R_St);
         return;
      end if;
      Ext2.readData (Volumes (Slot), Ino, Offset, Destination, Count, Bytes_Read, R_St);
      Reply_Label := Labels.Read_Label (R_St);
   end Read_Data;

   procedure Write_Data
     (Slot          : Mount_Slot;
      Object_ID     : VBP.Volume_Object_ID;
      Offset        : Unsigned_64;
      Source        : System.Address;
      Count         : Unsigned_64;
      Bytes_Written : out Unsigned_64;
      New_Size      : out Unsigned_64;
      Modified_Sec  : out Unsigned_64;
      Reply_Label   : out Unsigned_32)
   is
      Ino  : Ext2.Inode;
      R_St : Ext2.Read_Status;
      W_St : Ext2.Write_Status;
   begin
      Bytes_Written := 0;
      New_Size      := 0;
      Modified_Sec  := 0;
      if Unsigned_64 (Object_ID) > Unsigned_64 (Unsigned_32'Last) then
         Reply_Label := REPLY_ERR;
         return;
      end if;
      Ext2.readInode (Volumes (Slot), Unsigned_32 (Object_ID), Ino, R_St);
      if R_St /= Ext2.Read_Complete then
         Reply_Label := Labels.Read_Label (R_St);
         return;
      end if;
      Ext2.writeData
        (Volumes (Slot), Unsigned_32 (Object_ID), Ino, Offset,
         Source, Count, Bytes_Written, W_St);
      New_Size     := Ext2.fileSize (Ino);
      Modified_Sec := Unsigned_64 (Ino.modifiedTime);
      Reply_Label  := Labels.Write_Label (W_St);
   end Write_Data;

   procedure Create_File
     (Slot        : Mount_Slot;
      Dir_Object  : VBP.Volume_Object_ID;
      Name        : String;
      Attr        : out VBP.Object_Attr_Record;
      Reply_Label : out Unsigned_32)
   is
      New_Num : Unsigned_32 := 0;
      New_Ino : Ext2.Inode;
      W_St    : Ext2.Write_Status;
      R_St    : Ext2.Read_Status;
   begin
      Attr := VBP.Null_Object_Attr;
      if Unsigned_64 (Dir_Object) > Unsigned_64 (Unsigned_32'Last) then
         Reply_Label := REPLY_ERR;
         return;
      end if;
      Ext2.createFile (Volumes (Slot), Unsigned_32 (Dir_Object), Name, New_Num, W_St);
      if W_St /= Ext2.Write_Complete then
         Reply_Label := Labels.Write_Label (W_St);
         return;
      end if;
      Ext2.readInode (Volumes (Slot), New_Num, New_Ino, R_St);
      if R_St /= Ext2.Read_Complete then
         Reply_Label := Labels.Read_Label (R_St);
         return;
      end if;
      Attr        := Inode_To_Attr (New_Num, New_Ino);
      Reply_Label := REPLY_OK;
   end Create_File;

   procedure Resize_File
     (Slot        : Mount_Slot;
      Object_ID   : VBP.Volume_Object_ID;
      New_Size    : Unsigned_64;
      Attr        : out VBP.Object_Attr_Record;
      Reply_Label : out Unsigned_32)
   is
      Updated : Ext2.Inode;
      T_St    : Ext2.Truncate_Status;
   begin
      Attr := VBP.Null_Object_Attr;
      if Unsigned_64 (Object_ID) > Unsigned_64 (Unsigned_32'Last) then
         Reply_Label := REPLY_ERR;
         return;
      end if;
      if New_Size = 0 then
         Ext2.truncateToEmpty (Volumes (Slot), Unsigned_32 (Object_ID), Updated, T_St);
      else
         Ext2.resizeFile (Volumes (Slot), Unsigned_32 (Object_ID), New_Size, Updated, T_St);
      end if;
      if T_St = Ext2.Truncate_Complete then
         Attr := Inode_To_Attr (Unsigned_32 (Object_ID), Updated);
      end if;
      Reply_Label := Labels.Truncate_Label (T_St);
   end Resize_File;

   procedure Unlink
     (Slot        : Mount_Slot;
      Path        : String;
      Keep_Orphan : Boolean;
      Has_Attr    : out Boolean;
      Attr        : out VBP.Object_Attr_Record;
      Reply_Label : out Unsigned_32)
   is
      Unlinked_No : Unsigned_32 := 0;
      Unlinked    : Ext2.Inode := Ext2.NULL_INODE;
      Rem_St      : Ext2.Remove_Status;
   begin
      Has_Attr := False;
      Attr     := VBP.Null_Object_Attr;
      Ext2.unlinkPath (Volumes (Slot), Path, Keep_Orphan, Unlinked_No, Unlinked, Rem_St);
      if Unlinked_No /= 0
        or else (Rem_St = Ext2.Remove_Complete and then Unlinked.numHardLinks /= 0)
      then
         Has_Attr := True;
         Attr     := Inode_To_Attr (Unlinked_No, Unlinked);
      end if;
      Reply_Label := Labels.Remove_Label (Rem_St);
   end Unlink;

   procedure Reclaim_Object
     (Slot        : Mount_Slot;
      Object_ID   : VBP.Volume_Object_ID;
      Reply_Label : out Unsigned_32)
   is
      Rem_St : Ext2.Remove_Status;
   begin
      if Unsigned_64 (Object_ID) > Unsigned_64 (Unsigned_32'Last) then
         Reply_Label := REPLY_ERR;
         return;
      end if;
      Ext2.reclaimInode (Volumes (Slot), Unsigned_32 (Object_ID), Rem_St);
      Reply_Label := Labels.Remove_Label (Rem_St);
   end Reclaim_Object;

   procedure Rename
     (Slot          : Mount_Slot;
      Old_Path      : String;
      New_Path      : String;
      Keep_Replaced : Boolean;
      Has_Attr      : out Boolean;
      Attr          : out VBP.Object_Attr_Record;
      Reply_Label   : out Unsigned_32)
   is
      Rep_Num : Unsigned_32 := 0;
      Rep_Ino : Ext2.Inode := Ext2.NULL_INODE;
      Ren_St  : Ext2.Rename_Status;
   begin
      Has_Attr := False;
      Attr     := VBP.Null_Object_Attr;
      Ext2.renamePath (Volumes (Slot), Old_Path, New_Path, Keep_Replaced, Rep_Num, Rep_Ino, Ren_St);
      if Rep_Num /= 0
        or else (Ren_St = Ext2.Rename_Complete and then Rep_Ino.numHardLinks /= 0)
      then
         Has_Attr := True;
         Attr     := Inode_To_Attr (Rep_Num, Rep_Ino);
      end if;
      Reply_Label := Labels.Rename_Label (Ren_St);
   end Rename;

   procedure Make_Directory
     (Slot           : Mount_Slot;
      Path           : String;
      Created_Object : out VBP.Volume_Object_ID;
      Parent_Failed  : out Boolean;
      Reply_Label    : out Unsigned_32)
   is
      Created : Unsigned_32 := 0;
      L_St    : Ext2.Directory_Lookup_Status;
      W_St    : Ext2.Write_Status;
   begin
      Created_Object := VBP.No_Object;
      Parent_Failed  := False;
      Ext2.makeDirectoryPath (Volumes (Slot), Path, Created, L_St, W_St);
      if L_St /= Ext2.Lookup_Found then
         Parent_Failed := True;
         Reply_Label   := Labels.Lookup_Label (L_St);
      else
         Created_Object := VBP.Volume_Object_ID (Created);
         Reply_Label    := Labels.Write_Label (W_St);
      end if;
   end Make_Directory;

   procedure Remove_Directory
     (Slot           : Mount_Slot;
      Path           : String;
      Removed_Object : out VBP.Volume_Object_ID;
      Reply_Label    : out Unsigned_32)
   is
      Removed : Unsigned_32 := 0;
      Rem_St  : Ext2.Remove_Status;
   begin
      Ext2.removeDirectoryPath (Volumes (Slot), Path, Removed, Rem_St);
      Removed_Object := VBP.Volume_Object_ID (Removed);
      Reply_Label    := Labels.Remove_Label (Rem_St);
   end Remove_Directory;

   package Service is new CuBit.Foundation.Filesystem
     (Mount_Slot              => Mount_Slot,
      Service_Name            => "extfs",
      Service_Role            => F.No_Role,
      Mount_Volume            => Mount_Volume,
      Flush_Volume            => Flush_Volume,
      Retire_Volume           => Retire_Volume,
      Is_Dirty                => Is_Dirty,
      Should_Flush_On_Quiesce => Should_Flush_On_Quiesce,
      Rebind_Volume           => Rebind_Volume,
      Stat_Volume             => Stat_Volume,
      Lookup_Path             => Lookup_Path,
      Lookup_Child            => Lookup_Child,
      Stat_Object             => Stat_Object,
      Read_Dir                => Read_Dir,
      Read_Data               => Read_Data,
      Write_Data              => Write_Data,
      Create_File             => Create_File,
      Resize_File             => Resize_File,
      Unlink                  => Unlink,
      Reclaim_Object          => Reclaim_Object,
      Rename                  => Rename,
      Make_Directory          => Make_Directory,
      Remove_Directory        => Remove_Directory,
      Read_Dir_Pages          => Read_Dir_Pages);

begin
   Service.Run (Devmgr => Startup.Ready);
end main;
