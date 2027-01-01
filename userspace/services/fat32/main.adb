------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Isolated FAT32 volume-backend service (fat32.svc) built on the generic
--  CuBit.Foundation.Filesystem framework.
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
with Fat32;
with Fat32_Reply_Labels;
with Fat32_State; use Fat32_State;
with Startup;
with Volume_Admission;

procedure main is
   package F      renames CuBit.Foundation;
   package Labels renames Fat32_Reply_Labels;
   package VBP    renames CuBit.Volume_Backend_Protocol;

   use type Fat32.Status;
   use type Volume_Admission.Admission_Result;

   Mode_Type_Shift : constant := 12;
   Directory_Type  : constant Unsigned_16 := 8#04#;

   function Is_Directory_Inode (Ino : Fat32.Inode) return Boolean is
     (Shift_Right (Ino.typeAndPermissions, Mode_Type_Shift) = Directory_Type);

   function Inode_Size (Ino : Fat32.Inode) return Unsigned_64 is
     (Shift_Left (Unsigned_64 (Ino.sizeHi_DirACL), 32) or Unsigned_64 (Ino.sizeLo));

   function Mount_Flags_Of (Vol : Fat32.Volume) return Unsigned_32 is
      Flags : Unsigned_32 := 0;
      Sess  : constant CuBit.Block_Devices.Device_Session := Fat32.Session (Vol);
   begin
      if Fat32.Read_Only (Vol) or else Fat32.Quarantined (Vol) then
         Flags := Flags or VBP.Flag_Read_Only;
      end if;
      if CuBit.Block_Devices.Can_Persist (Sess.description) then
         Flags := Flags or VBP.Flag_Durable_Flush;
      end if;
      return Flags;
   end Mount_Flags_Of;

   function Inode_To_Attr
     (Obj_Num : Unsigned_32;
      Ino     : Fat32.Inode) return VBP.Object_Attr_Record
   is
      Kind      : constant VBP.Object_Kind :=
        (if Is_Directory_Inode (Ino) then VBP.Kind_Directory else VBP.Kind_Regular);
      Obj_Flags : Unsigned_32 := 0;
   begin
      if Ino.modifiedTime = 0 then
         Obj_Flags := Obj_Flags or VBP.Object_Flag_No_Times;
      end if;
      return
        (Object_ID    => VBP.Volume_Object_ID (Obj_Num),
         Size_Bytes   => Inode_Size (Ino),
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
      Kind        := VBP.Backend_FAT32;
      Flags       := 0;
      Block_Size  := 4_096;
      Fat32.Mount
        (V            => Volumes (Slot),
         Endpoint     => Endpoint,
         Key          => Volume_Key,
         Loan         => Loan,
         Buffer       => Buffer,
         Buffer_Bytes => Buffer_Bytes,
         Window       => (First => Window_First, Blocks => Window_Blocks),
         Result       => Result);
      if Result = Volume_Admission.Admitted then
         Root_Object := VBP.Volume_Object_ID (Fat32.Root_Number);
         Kind        := VBP.Backend_FAT32;
         Flags       := Mount_Flags_Of (Volumes (Slot));
         Block_Size  := Fat32.Cluster_Bytes (Volumes (Slot));
      end if;
   end Mount_Volume;

   procedure Flush_Volume
     (Slot        : Mount_Slot;
      Detach      : Boolean;
      Dirty_After : out Boolean;
      Reply_Label : out Unsigned_32)
   is
      St : Fat32.Status := Fat32.Done;
   begin
      Fat32.Flush (Volumes (Slot), St);
      if Detach and then St = Fat32.Done then
         Fat32.Retire (Volumes (Slot));
      end if;
      Dirty_After := Fat32.Unflushed (Volumes (Slot));
      Reply_Label := Labels.Status_Label (St);
   end Flush_Volume;

   procedure Retire_Volume (Slot : Mount_Slot) is
   begin
      Fat32.Retire (Volumes (Slot));
   end Retire_Volume;

   function Is_Dirty (Slot : Mount_Slot) return Boolean is
     (Fat32.Unflushed (Volumes (Slot)));

   function Should_Flush_On_Quiesce (Slot : Mount_Slot) return Boolean is
      Sess : constant CuBit.Block_Devices.Device_Session := Fat32.Session (Volumes (Slot));
   begin
      return not Fat32.Read_Only (Volumes (Slot))
        and then not Fat32.Quarantined (Volumes (Slot))
        and then CuBit.Block_Devices.Can_Persist (Sess.description);
   end Should_Flush_On_Quiesce;

   procedure Rebind_Volume
     (Slot         : Mount_Slot;
      Endpoint     : CuBit.Handles.Endpoint;
      Loan         : CuBit.Memory_Loans.Buffer;
      Buffer       : System.Address;
      Buffer_Bytes : Unsigned_32;
      OK           : out Boolean)
   is
   begin
      Fat32.Rebind_Session
        (V            => Volumes (Slot),
         Endpoint     => Endpoint,
         Loan         => Loan,
         Buffer       => Buffer,
         Buffer_Bytes => Buffer_Bytes,
         OK           => OK);
   end Rebind_Volume;

   procedure Stat_Volume
     (Slot : Mount_Slot;
      Stat : out VBP.Volume_Stat_Record)
   is
      Total : constant Unsigned_64 := Fat32.Total_Clusters (Volumes (Slot));
      Free  : constant Unsigned_64 :=
        Unsigned_64'Min (Fat32.Free_Clusters (Volumes (Slot)), Total);
   begin
      Stat :=
        (Kind             => VBP.Backend_FAT32,
         Flags            => Mount_Flags_Of (Volumes (Slot)),
         Block_Size       => Fat32.Cluster_Bytes (Volumes (Slot)),
         Dirty_Flag       => (if Fat32.Unflushed (Volumes (Slot)) then 1 else 0),
         Total_Blocks     => Total,
         Free_Blocks      => Free,
         Releasing_Blocks => 0,
         Total_Inodes     => 0,
         Free_Inodes      => 0,
         Reserved         => 0);
   end Stat_Volume;

   procedure Lookup_Path
     (Slot        : Mount_Slot;
      Path        : String;
      Attr        : out VBP.Object_Attr_Record;
      Reply_Label : out Unsigned_32)
   is
      Obj_Num : Unsigned_32 := 0;
      St      : Fat32.Status;
      Ino     : Fat32.Inode;
   begin
      Attr := VBP.Null_Object_Attr;
      Fat32.Resolve (Volumes (Slot), Path, Obj_Num, St);
      if St /= Fat32.Done then
         Reply_Label := Labels.Status_Label (St);
         return;
      end if;
      Fat32.Read_Object (Volumes (Slot), Obj_Num, Ino, St);
      if St /= Fat32.Done then
         Reply_Label := Labels.Status_Label (St);
         return;
      end if;
      Attr        := Inode_To_Attr (Obj_Num, Ino);
      Reply_Label := REPLY_OK;
   end Lookup_Path;

   procedure Lookup_Child
     (Slot        : Mount_Slot;
      Dir_Object  : VBP.Volume_Object_ID;
      Name        : String;
      Attr        : out VBP.Object_Attr_Record;
      Reply_Label : out Unsigned_32)
   is
      Dir_Ino   : Fat32.Inode;
      Child_Ino : Fat32.Inode;
      Child_Num : Unsigned_32 := 0;
      St        : Fat32.Status;
   begin
      Attr := VBP.Null_Object_Attr;
      if Unsigned_64 (Dir_Object) > Unsigned_64 (Unsigned_32'Last) then
         Reply_Label := REPLY_ERR;
         return;
      end if;
      Fat32.Read_Object (Volumes (Slot), Unsigned_32 (Dir_Object), Dir_Ino, St);
      if St /= Fat32.Done then
         Reply_Label := Labels.Status_Label (St);
         return;
      elsif not Is_Directory_Inode (Dir_Ino) then
         Reply_Label := REPLY_WRONG_OBJECT_TYPE;
         return;
      end if;
      Fat32.Lookup (Volumes (Slot), Dir_Ino, Name, Child_Num, St);
      if St /= Fat32.Done then
         Reply_Label := Labels.Status_Label (St);
         return;
      end if;
      Fat32.Read_Object (Volumes (Slot), Child_Num, Child_Ino, St);
      if St /= Fat32.Done then
         Reply_Label := Labels.Status_Label (St);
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
      Ino : Fat32.Inode;
      St  : Fat32.Status;
   begin
      Attr := VBP.Null_Object_Attr;
      if Unsigned_64 (Object_ID) > Unsigned_64 (Unsigned_32'Last) then
         Reply_Label := REPLY_ERR;
         return;
      end if;
      Fat32.Read_Object (Volumes (Slot), Unsigned_32 (Object_ID), Ino, St);
      if St /= Fat32.Done then
         Reply_Label := Labels.Status_Label (St);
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
      Dir_Ino : Fat32.Inode;
      St      : Fat32.Status;
      Dir_St  : Fat32.Status;
   begin
      Entry_Count := 0;
      Next_Cursor := 0;
      At_End      := False;
      if Unsigned_64 (Dir_Object) > Unsigned_64 (Unsigned_32'Last) then
         Reply_Label := REPLY_ERR;
         return;
      end if;
      Fat32.Read_Object (Volumes (Slot), Unsigned_32 (Dir_Object), Dir_Ino, St);
      if St /= Fat32.Done then
         Reply_Label := Labels.Status_Label (St);
         return;
      elsif not Is_Directory_Inode (Dir_Ino) then
         Reply_Label := REPLY_WRONG_OBJECT_TYPE;
         return;
      end if;
      Fat32.Read_Directory_Page
        (Volumes (Slot), Dir_Ino, Cursor, Dir_Records, Entry_Count, Next_Cursor, Dir_St);
      if Dir_St not in Fat32.Done | Fat32.Listing_End then
         Reply_Label := Labels.Status_Label (Dir_St);
         return;
      end if;
      if Unsigned_64 (Entry_Count) * Unsigned_64 (VBP.Backend_Dir_Entry_Bytes) > Out_Capacity then
         Reply_Label := REPLY_NO_SPACE;
         return;
      end if;
      for I in 0 .. Entry_Count - 1 loop
         declare
            Src : Fat32.Listed_Record renames Dir_Records (I);
            Ent : VBP.Backend_Dir_Entry :=
              (Object_ID   => VBP.Volume_Object_ID (Src.Number),
               Next_Cursor => Next_Cursor,
               Kind        => Src.Kind,
               Has_Stat    => 0,
               Name_Len    => Src.Length,
               others      => <>);
            Ino : Fat32.Inode;
            S2  : Fat32.Status;
            Enc : VBP.Dir_Entry_Bytes_Array;
            --  SEC-025: own write into service-owned ring arena or mapped output loan.
            Dst : VBP.Dir_Entry_Bytes_Array
              with Import,
                   Address => Out_Addr + Storage_Offset (I * VBP.Backend_Dir_Entry_Bytes);
         begin
            for K in 1 .. Src.Length loop
               Ent.Name (K) := Src.Name (K);
            end loop;
            if Want_Stat then
               Fat32.Read_Object (Volumes (Slot), Src.Number, Ino, S2);
               if S2 = Fat32.Done then
                  Ent.Size_Bytes   := Inode_Size (Ino);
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
      At_End      := (Dir_St = Fat32.Listing_End);
      Reply_Label := REPLY_OK;
   end Read_Dir;

   procedure Read_Data
     (Slot        : Mount_Slot;
      Object_ID   : VBP.Volume_Object_ID;
      Offset      : Unsigned_64;
      Destination : System.Address;
      Count       : Unsigned_64;
      Bytes_Read  : out Unsigned_64;
      Reply_Label : out Unsigned_32)
   is
      Ino : Fat32.Inode;
      St  : Fat32.Status;
   begin
      Bytes_Read := 0;
      if Unsigned_64 (Object_ID) > Unsigned_64 (Unsigned_32'Last) then
         Reply_Label := REPLY_ERR;
         return;
      end if;
      Fat32.Read_Object (Volumes (Slot), Unsigned_32 (Object_ID), Ino, St);
      if St /= Fat32.Done then
         Reply_Label := Labels.Status_Label (St);
         return;
      end if;
      Fat32.Read_Data (Volumes (Slot), Ino, Offset, Destination, Count, Bytes_Read, St);
      Reply_Label := Labels.Status_Label (St);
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
      Ino : Fat32.Inode;
      St  : Fat32.Status;
   begin
      Bytes_Written := 0;
      New_Size      := 0;
      Modified_Sec  := 0;
      if Unsigned_64 (Object_ID) > Unsigned_64 (Unsigned_32'Last) then
         Reply_Label := REPLY_ERR;
         return;
      end if;
      Fat32.Read_Object (Volumes (Slot), Unsigned_32 (Object_ID), Ino, St);
      if St /= Fat32.Done then
         Reply_Label := Labels.Status_Label (St);
         return;
      end if;
      Fat32.Write_Data
        (Volumes (Slot), Unsigned_32 (Object_ID), Ino, Offset,
         Source, Count, Bytes_Written, St);
      New_Size     := Inode_Size (Ino);
      Modified_Sec := Unsigned_64 (Ino.modifiedTime);
      Reply_Label  := Labels.Status_Label (St);
   end Write_Data;

   procedure Create_File
     (Slot        : Mount_Slot;
      Dir_Object  : VBP.Volume_Object_ID;
      Name        : String;
      Attr        : out VBP.Object_Attr_Record;
      Reply_Label : out Unsigned_32)
   is
      New_Num : Unsigned_32 := 0;
      New_Ino : Fat32.Inode;
      St      : Fat32.Status;
   begin
      Attr := VBP.Null_Object_Attr;
      if Unsigned_64 (Dir_Object) > Unsigned_64 (Unsigned_32'Last) then
         Reply_Label := REPLY_ERR;
         return;
      end if;
      Fat32.Create_File (Volumes (Slot), Unsigned_32 (Dir_Object), Name, New_Num, St);
      if St /= Fat32.Done then
         Reply_Label := Labels.Status_Label (St);
         return;
      end if;
      Fat32.Read_Object (Volumes (Slot), New_Num, New_Ino, St);
      if St /= Fat32.Done then
         Reply_Label := Labels.Status_Label (St);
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
      Updated : Fat32.Inode;
      St      : Fat32.Status;
   begin
      Attr := VBP.Null_Object_Attr;
      if Unsigned_64 (Object_ID) > Unsigned_64 (Unsigned_32'Last) then
         Reply_Label := REPLY_ERR;
         return;
      end if;
      Fat32.Resize (Volumes (Slot), Unsigned_32 (Object_ID), New_Size, Updated, St);
      if St = Fat32.Done then
         Attr := Inode_To_Attr (Unsigned_32 (Object_ID), Updated);
      end if;
      Reply_Label := Labels.Status_Label (St);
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
      Unlinked    : Fat32.Inode;
      St          : Fat32.Status;
   begin
      Has_Attr := False;
      Attr     := VBP.Null_Object_Attr;
      Fat32.Unlink (Volumes (Slot), Path, Keep_Orphan, Unlinked_No, Unlinked, St);
      if St = Fat32.Done and then Unlinked_No /= 0 then
         Has_Attr := True;
         Attr     := Inode_To_Attr (Unlinked_No, Unlinked);
      end if;
      Reply_Label := Labels.Status_Label (St);
   end Unlink;

   procedure Reclaim_Object
     (Slot        : Mount_Slot;
      Object_ID   : VBP.Volume_Object_ID;
      Reply_Label : out Unsigned_32)
   is
      St : Fat32.Status;
   begin
      if Unsigned_64 (Object_ID) > Unsigned_64 (Unsigned_32'Last) then
         Reply_Label := REPLY_ERR;
         return;
      end if;
      Fat32.Reclaim (Volumes (Slot), Unsigned_32 (Object_ID), St);
      Reply_Label := Labels.Status_Label (St);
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
      Rep_Ino : Fat32.Inode;
      St      : Fat32.Status;
   begin
      Has_Attr := False;
      Attr     := VBP.Null_Object_Attr;
      Fat32.Rename (Volumes (Slot), Old_Path, New_Path, Keep_Replaced, Rep_Num, Rep_Ino, St);
      if Rep_Num /= 0 and then (Keep_Replaced or else Rep_Ino.numHardLinks /= 0) then
         Has_Attr := True;
         Attr     := Inode_To_Attr (Rep_Num, Rep_Ino);
      end if;
      Reply_Label := Labels.Status_Label (St);
   end Rename;

   procedure Make_Directory
     (Slot           : Mount_Slot;
      Path           : String;
      Created_Object : out VBP.Volume_Object_ID;
      Parent_Failed  : out Boolean;
      Reply_Label    : out Unsigned_32)
   is
      Created   : Unsigned_32 := 0;
      Parent_St : Fat32.Status;
      St        : Fat32.Status;
   begin
      Created_Object := VBP.No_Object;
      Parent_Failed  := False;
      Fat32.Make_Directory (Volumes (Slot), Path, Created, Parent_St, St);
      if Parent_St /= Fat32.Done then
         Parent_Failed := True;
         Reply_Label   := Labels.Status_Label (Parent_St);
      else
         Created_Object := VBP.Volume_Object_ID (Created);
         Reply_Label    := Labels.Status_Label (St);
      end if;
   end Make_Directory;

   procedure Remove_Directory
     (Slot           : Mount_Slot;
      Path           : String;
      Removed_Object : out VBP.Volume_Object_ID;
      Reply_Label    : out Unsigned_32)
   is
      Removed : Unsigned_32 := 0;
      St      : Fat32.Status;
   begin
      Fat32.Remove_Directory (Volumes (Slot), Path, Removed, St);
      Removed_Object := VBP.Volume_Object_ID (Removed);
      Reply_Label    := Labels.Status_Label (St);
   end Remove_Directory;

   package Service is new CuBit.Foundation.Filesystem
     (Mount_Slot              => Mount_Slot,
      Service_Name            => "fat32",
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
      Remove_Directory        => Remove_Directory);

begin
   Service.Run (Devmgr => Startup.Ready);
end main;
