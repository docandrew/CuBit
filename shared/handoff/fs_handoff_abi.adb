------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Pure SPARK implementation of FS_Handoff_ABI wire codecs and lock-table
--  consistency checker for HOTSWAP-001.3.
------------------------------------------------------------------------------
pragma Ada_2022;

package body FS_Handoff_ABI with SPARK_Mode is

   ---------------------------------------------------------------------------
   --  1. Volumes Section
   ---------------------------------------------------------------------------
   procedure Encode_Volume_Meta
     (Buf  : in out SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Meta : Volume_Meta)
   is
   begin
      SHA.Write_LE32 (Buf, Off, Meta.Volume_Count);
      SHA.Write_LE32 (Buf, Off + 4, Meta.System_Volume);
      SHA.Write_LE32 (Buf, Off + 8, Meta.Default_Write_Volume);
      Buf (Off + 12) := Meta.System_Rank;
      Buf (Off + 13) := 0;
      SHA.Write_LE16 (Buf, Off + 14, Meta.Endpoint_Count);
   end Encode_Volume_Meta;

   procedure Decode_Volume_Meta
     (Buf  : SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Meta : out Volume_Meta;
      OK   : out Boolean)
   is
      V_Count   : constant Unsigned_32 := SHA.Read_LE32 (Buf, Off);
      Sys_Vol   : constant Unsigned_32 := SHA.Read_LE32 (Buf, Off + 4);
      Def_Write : constant Unsigned_32 := SHA.Read_LE32 (Buf, Off + 8);
      Sys_Rank  : constant Unsigned_8  := Buf (Off + 12);
      Reserved  : constant Unsigned_8  := Buf (Off + 13);
      Ep_Count  : constant Unsigned_16 := SHA.Read_LE16 (Buf, Off + 14);
   begin
      Meta := (others => <>);
      if V_Count > Max_Volumes
        or else Sys_Vol > V_Count
        or else Def_Write > V_Count
        or else Sys_Rank > 3
        or else (Sys_Vol = 0) /= (Sys_Rank = 0)
        or else Reserved /= 0
        or else Ep_Count > Max_Exported_Endpoints
      then
         OK := False;
         return;
      end if;

      Meta :=
        (Volume_Count         => V_Count,
         System_Volume        => Sys_Vol,
         System_Rank          => Sys_Rank,
         Default_Write_Volume => Def_Write,
         Endpoint_Count       => Ep_Count);
      OK := True;
   end Decode_Volume_Meta;

   procedure Encode_Volume_Record
     (Buf  : in out SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : Volume_Record)
   is
   begin
      SHA.Write_LE32 (Buf, Off, Item.Volume_Index);
      SHA.Write_LE32 (Buf, Off + 4, Item.Transfer_Pages);
      SHA.Write_LE64 (Buf, Off + 8, Item.Ready_Role);
      Buf (Off + 16) := Unsigned_8 (Item.Name_Length);
      Buf (Off + 17) := Item.Flags;
      SHA.Write_LE16 (Buf, Off + 18, Item.Endpoint_Slot);
      Buf (Off + 20) := Item.Backend_Kind;
      Buf (Off + 21) := 0;
      SHA.Write_LE16 (Buf, Off + 22, Item.Backend_Ep_Slot);
      SHA.Write_LE64 (Buf, Off + 24, Item.Mount_ID);
      for I in 1 .. Max_Volume_Name loop
         if I <= Item.Name_Length then
            Buf (Off + 32 + (I - 1)) := Character'Pos (Item.Name (I));
         else
            Buf (Off + 32 + (I - 1)) := 0;
         end if;
      end loop;
   end Encode_Volume_Record;

   procedure Decode_Volume_Record
     (Buf  : SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : out Volume_Record;
      OK   : out Boolean)
   is
      Vol_Idx  : constant Unsigned_32 := SHA.Read_LE32 (Buf, Off);
      Xfer_Pgs : constant Unsigned_32 := SHA.Read_LE32 (Buf, Off + 4);
      Role     : constant Unsigned_64 := SHA.Read_LE64 (Buf, Off + 8);
      Name_Len : constant Unsigned_8  := Buf (Off + 16);
      Flags    : constant Unsigned_8  := Buf (Off + 17);
      Ep_Slot  : constant Unsigned_16 := SHA.Read_LE16 (Buf, Off + 18);
      B_Kind   : constant Unsigned_8  := Buf (Off + 20);
      B_Ep     : constant Unsigned_16 := SHA.Read_LE16 (Buf, Off + 22);
      Mnt_ID   : constant Unsigned_64 := SHA.Read_LE64 (Buf, Off + 24);
      Name_Buf : String (1 .. Max_Volume_Name) := [others => ' '];
   begin
      Item := (others => <>);
      if Vol_Idx not in 1 .. Max_Volumes
        or else Xfer_Pgs not in 1 .. 4096
        or else Name_Len not in 1 .. Max_Volume_Name
        or else Ep_Slot > Max_Exported_Endpoints
        or else B_Ep > Max_Exported_Endpoints
        or else B_Kind > 4
      then
         OK := False;
         return;
      end if;

      for I in 1 .. Natural (Name_Len) loop
         declare
            B : constant Unsigned_8 := Buf (Off + 32 + (I - 1));
         begin
            if B < 32 or else B > 126 then
               OK := False;
               return;
            end if;
            Name_Buf (I) := Character'Val (B);
         end;
      end loop;

      Item :=
        (Volume_Index    => Vol_Idx,
         Name_Length     => Natural (Name_Len),
         Name            => Name_Buf,
         Transfer_Pages  => Xfer_Pgs,
         Ready_Role      => Role,
         Flags           => Flags,
         Endpoint_Slot   => Ep_Slot,
         Backend_Kind    => B_Kind,
         Backend_Ep_Slot => B_Ep,
         Mount_ID        => Mnt_ID);
      OK := True;
   end Decode_Volume_Record;

   ---------------------------------------------------------------------------
   --  2. Open Handles Section
   ---------------------------------------------------------------------------
   procedure Encode_Handle_Meta
     (Buf  : in out SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Meta : Handle_Meta)
   is
   begin
      SHA.Write_LE32 (Buf, Off, Meta.Handle_Count);
      SHA.Write_LE32 (Buf, Off + 4, Meta.Plain_Cursor);
      SHA.Write_LE64 (Buf, Off + 8, Meta.Version_Clock);
      SHA.Write_LE64 (Buf, Off + 16, 0);
   end Encode_Handle_Meta;

   procedure Decode_Handle_Meta
     (Buf  : SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Meta : out Handle_Meta;
      OK   : out Boolean)
   is
      Count  : constant Unsigned_32 := SHA.Read_LE32 (Buf, Off);
      Cursor : constant Unsigned_32 := SHA.Read_LE32 (Buf, Off + 4);
      Clock  : constant Unsigned_64 := SHA.Read_LE64 (Buf, Off + 8);
      Res    : constant Unsigned_64 := SHA.Read_LE64 (Buf, Off + 16);
   begin
      Meta := (others => <>);
      if Count > Max_Handles
        or else Cursor not in 64 .. Max_Handles - 1
        or else Res /= 0
      then
         OK := False;
         return;
      end if;
      Meta := (Handle_Count => Count, Plain_Cursor => Cursor, Version_Clock => Clock);
      OK := True;
   end Decode_Handle_Meta;

   procedure Encode_Handle_Record
     (Buf  : in out SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : Handle_Record)
   is
   begin
      SHA.Write_LE32 (Buf, Off, Item.Slot);
      SHA.Write_LE32 (Buf, Off + 4, Item.Generation);
      Buf (Off + 8)  := Item.Filesystem_Kind;
      Buf (Off + 9)  := Item.Object_Kind;
      Buf (Off + 10) := Item.Open_Rights;
      Buf (Off + 11) := Item.Flags;
      SHA.Write_LE32 (Buf, Off + 12, Item.Volume_Index);
      SHA.Write_LE32 (Buf, Off + 16, Unsigned_32 (Item.Inode_Num and 16#FFFF_FFFF#));
      SHA.Write_LE32 (Buf, Off + 20, Item.CPIO_File_Idx);
      SHA.Write_LE64 (Buf, Off + 24, Item.Offset);
      SHA.Write_LE64 (Buf, Off + 32, Item.Owner_PID);
      SHA.Write_LE64 (Buf, Off + 40, Item.Inode_Num);
      SHA.Write_LE64 (Buf, Off + 48, 0);
   end Encode_Handle_Record;

   procedure Decode_Handle_Record
     (Buf  : SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : out Handle_Record;
      OK   : out Boolean)
   is
      Slot       : constant Unsigned_32 := SHA.Read_LE32 (Buf, Off);
      Gen        : constant Unsigned_32 := SHA.Read_LE32 (Buf, Off + 4);
      FS_Kind    : constant Unsigned_8  := Buf (Off + 8);
      Obj_Kind   : constant Unsigned_8  := Buf (Off + 9);
      Rights     : constant Unsigned_8  := Buf (Off + 10);
      Flags      : constant Unsigned_8  := Buf (Off + 11);
      Vol_Idx    : constant Unsigned_32 := SHA.Read_LE32 (Buf, Off + 12);
      Inode_Lo   : constant Unsigned_32 := SHA.Read_LE32 (Buf, Off + 16);
      Cpio_Idx   : constant Unsigned_32 := SHA.Read_LE32 (Buf, Off + 20);
      Offset     : constant Unsigned_64 := SHA.Read_LE64 (Buf, Off + 24);
      Owner      : constant Unsigned_64 := SHA.Read_LE64 (Buf, Off + 32);
      Inode_Full : constant Unsigned_64 := SHA.Read_LE64 (Buf, Off + 40);
   begin
      Item := (others => <>);
      if Slot >= Max_Handles
        or else Gen = 0
        or else FS_Kind > FS_Kind_Bcachefs
        or else Obj_Kind > Obj_Kind_Directory
        or else Vol_Idx not in 1 .. Max_Volumes
      then
         OK := False;
         return;
      end if;

      Item :=
        (Slot            => Slot,
         Generation      => Gen,
         Filesystem_Kind => FS_Kind,
         Object_Kind     => Obj_Kind,
         Open_Rights     => Rights,
         Flags           => Flags,
         Volume_Index    => Vol_Idx,
         Inode_Num       => (if Inode_Full /= 0 then Inode_Full else Unsigned_64 (Inode_Lo)),
         CPIO_File_Idx   => Cpio_Idx,
         Offset          => Offset,
         Owner_PID       => Owner);
      OK := True;
   end Decode_Handle_Record;

   ---------------------------------------------------------------------------
   --  3. Advisory File Locks Section + Consistency Checker
   ---------------------------------------------------------------------------
   procedure Encode_Lock_Record
     (Buf  : in out SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : Lock_Record)
   is
   begin
      SHA.Write_LE32 (Buf, Off, Item.Slot);
      Buf (Off + 4) := Item.Mode;
      Buf (Off + 5) := 0;
      Buf (Off + 6) := 0;
      Buf (Off + 7) := 0;
      SHA.Write_LE64 (Buf, Off + 8, Item.Object_Key);
      SHA.Write_LE64 (Buf, Off + 16, 0);
   end Encode_Lock_Record;

   procedure Decode_Lock_Record
     (Buf  : SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : out Lock_Record;
      OK   : out Boolean)
   is
      Slot : constant Unsigned_32 := SHA.Read_LE32 (Buf, Off);
      Mode : constant Unsigned_8  := Buf (Off + 4);
      Key  : constant Unsigned_64 := SHA.Read_LE64 (Buf, Off + 8);
   begin
      Item := (others => <>);
      if Slot >= Max_Handles or else Mode not in Lock_Mode_Shared .. Lock_Mode_Exclusive then
         OK := False;
         return;
      end if;
      Item := (Slot => Slot, Object_Key => Key, Mode => Mode);
      OK := True;
   end Decode_Lock_Record;

   function Locks_Consistent (Items : Lock_Record_Array) return Boolean is
   begin
      for I in Items'Range loop
         if Items (I).Slot >= Max_Handles
           or else Items (I).Mode not in Lock_Mode_Shared .. Lock_Mode_Exclusive
         then
            return False;
         end if;
         for J in Items'Range loop
            if I /= J then
               if Items (I).Slot = Items (J).Slot then
                  return False;
               end if;
               if Items (I).Object_Key = Items (J).Object_Key
                 and then (Items (I).Mode /= Lock_Mode_Shared
                           or else Items (J).Mode /= Lock_Mode_Shared)
               then
                  return False;
               end if;
            end if;
            pragma Loop_Invariant
              (for all K in Items'First .. J =>
                 (if I /= K then
                    Items (I).Slot /= Items (K).Slot
                    and then (if Items (I).Object_Key = Items (K).Object_Key then
                                Items (I).Mode = Lock_Mode_Shared
                                and then Items (K).Mode = Lock_Mode_Shared)));
         end loop;
         pragma Loop_Invariant
           (for all A in Items'First .. I =>
              Items (A).Slot < Max_Handles
              and then Items (A).Mode in Lock_Mode_Shared .. Lock_Mode_Exclusive
              and then (for all B in Items'Range =>
                          (if A /= B then
                             Items (A).Slot /= Items (B).Slot
                             and then (if Items (A).Object_Key = Items (B).Object_Key then
                                         Items (A).Mode = Lock_Mode_Shared
                                         and then Items (B).Mode = Lock_Mode_Shared))));
      end loop;
      return True;
   end Locks_Consistent;

   ---------------------------------------------------------------------------
   --  4. Gone Marks & Unlinked Orphans
   ---------------------------------------------------------------------------
   procedure Encode_Gone_Record
     (Buf  : in out SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : Gone_Record)
   is
   begin
      SHA.Write_LE32 (Buf, Off, Item.Slot);
      SHA.Write_LE32 (Buf, Off + 4, Item.Generation);
      SHA.Write_LE64 (Buf, Off + 8, Item.Owner_PID);
      Buf (Off + 16) := Item.Reason;
      for I in 17 .. 23 loop
         Buf (Off + I) := 0;
      end loop;
   end Encode_Gone_Record;

   procedure Decode_Gone_Record
     (Buf  : SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : out Gone_Record;
      OK   : out Boolean)
   is
      Slot   : constant Unsigned_32 := SHA.Read_LE32 (Buf, Off);
      Gen    : constant Unsigned_32 := SHA.Read_LE32 (Buf, Off + 4);
      Owner  : constant Unsigned_64 := SHA.Read_LE64 (Buf, Off + 8);
      Reason : constant Unsigned_8  := Buf (Off + 16);
   begin
      Item := (others => <>);
      if Slot >= Max_Handles or else Gen = 0 then
         OK := False;
         return;
      end if;
      Item := (Slot => Slot, Generation => Gen, Owner_PID => Owner, Reason => Reason);
      OK := True;
   end Decode_Gone_Record;

   procedure Encode_Orphan_Record
     (Buf  : in out SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : Orphan_Record)
   is
   begin
      SHA.Write_LE32 (Buf, Off, Item.Volume_Index);
      SHA.Write_LE32 (Buf, Off + 4, 0);
      SHA.Write_LE64 (Buf, Off + 8, Item.Inode_Num);
   end Encode_Orphan_Record;

   procedure Decode_Orphan_Record
     (Buf  : SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : out Orphan_Record;
      OK   : out Boolean)
   is
      Vol   : constant Unsigned_32 := SHA.Read_LE32 (Buf, Off);
      Inode : constant Unsigned_64 := SHA.Read_LE64 (Buf, Off + 8);
   begin
      Item := (others => <>);
      if Vol not in 1 .. Max_Volumes or else Inode = 0 then
         OK := False;
         return;
      end if;
      Item := (Volume_Index => Vol, Inode_Num => Inode);
      OK := True;
   end Decode_Orphan_Record;

   ---------------------------------------------------------------------------
   --  5. NVMe Controller State Section
   ---------------------------------------------------------------------------
   procedure Encode_NVMe_State
     (Buf  : in out SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : NVMe_State_Record)
   is
   begin
      SHA.Write_LE64 (Buf, Off, Item.BAR0_Phys);
      SHA.Write_LE64 (Buf, Off + 8, Item.DMA_Phys);
      SHA.Write_LE64 (Buf, Off + 16, Item.NS_Block_Count);
      SHA.Write_LE32 (Buf, Off + 24, Item.NS_Sector_Size);
      SHA.Write_LE32 (Buf, Off + 28, Item.Max_Transfer_Bytes);
      Buf (Off + 32) := Item.Flags;
      Buf (Off + 33) := Item.PCI_Bus;
      Buf (Off + 34) := Item.PCI_Device;
      Buf (Off + 35) := Item.PCI_Function;
      Buf (Off + 36) := Unsigned_8 (Item.Model_Length);
      Buf (Off + 37) := Unsigned_8 (Item.Serial_Length);
      Buf (Off + 38) := 0;
      Buf (Off + 39) := 0;
      SHA.Write_LE64 (Buf, Off + 40, Item.Controller_Generation);
      for I in 1 .. Max_NVMe_Model loop
         if I <= Item.Model_Length then
            Buf (Off + 48 + (I - 1)) := Character'Pos (Item.Model (I));
         else
            Buf (Off + 48 + (I - 1)) := 0;
         end if;
      end loop;
      for I in 1 .. Max_NVMe_Serial loop
         if I <= Item.Serial_Length then
            Buf (Off + 88 + (I - 1)) := Character'Pos (Item.Serial (I));
         else
            Buf (Off + 88 + (I - 1)) := 0;
         end if;
      end loop;
      for I in 108 .. 127 loop
         Buf (Off + I) := 0;
      end loop;
   end Encode_NVMe_State;

   procedure Decode_NVMe_State
     (Buf  : SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : out NVMe_State_Record;
      OK   : out Boolean)
   is
      BAR0       : constant Unsigned_64 := SHA.Read_LE64 (Buf, Off);
      DMA        : constant Unsigned_64 := SHA.Read_LE64 (Buf, Off + 8);
      Blocks     : constant Unsigned_64 := SHA.Read_LE64 (Buf, Off + 16);
      Sec_Size   : constant Unsigned_32 := SHA.Read_LE32 (Buf, Off + 24);
      Max_Xfer   : constant Unsigned_32 := SHA.Read_LE32 (Buf, Off + 28);
      Flags      : constant Unsigned_8  := Buf (Off + 32);
      Bus        : constant Unsigned_8  := Buf (Off + 33);
      Dev        : constant Unsigned_8  := Buf (Off + 34);
      Func       : constant Unsigned_8  := Buf (Off + 35);
      Model_Len  : constant Unsigned_8  := Buf (Off + 36);
      Serial_Len : constant Unsigned_8  := Buf (Off + 37);
      Gen        : constant Unsigned_64 := SHA.Read_LE64 (Buf, Off + 40);
      Model_Buf  : String (1 .. Max_NVMe_Model)  := [others => ' '];
      Serial_Buf : String (1 .. Max_NVMe_Serial) := [others => ' '];
   begin
      Item := (others => <>);
      if BAR0 = 0
        or else Blocks = 0
        or else not Valid_Sector_Size (Sec_Size)
        or else Max_Xfer < Sec_Size
        or else Model_Len > Max_NVMe_Model
        or else Serial_Len > Max_NVMe_Serial
      then
         OK := False;
         return;
      end if;

      for I in 1 .. Natural (Model_Len) loop
         declare
            B : constant Unsigned_8 := Buf (Off + 48 + (I - 1));
         begin
            if B < 32 or else B > 126 then
               OK := False;
               return;
            end if;
            Model_Buf (I) := Character'Val (B);
         end;
      end loop;

      for I in 1 .. Natural (Serial_Len) loop
         declare
            B : constant Unsigned_8 := Buf (Off + 88 + (I - 1));
         begin
            if B < 32 or else B > 126 then
               OK := False;
               return;
            end if;
            Serial_Buf (I) := Character'Val (B);
         end;
      end loop;

      Item :=
        (BAR0_Phys             => BAR0,
         DMA_Phys              => DMA,
         NS_Block_Count        => Blocks,
         NS_Sector_Size        => Sec_Size,
         Max_Transfer_Bytes    => Max_Xfer,
         Flags                 => Flags,
         PCI_Bus               => Bus,
         PCI_Device            => Dev,
         PCI_Function          => Func,
         Controller_Generation => Gen,
         Model_Length          => Natural (Model_Len),
         Model                 => Model_Buf,
         Serial_Length         => Natural (Serial_Len),
         Serial                => Serial_Buf);
      OK := True;
   end Decode_NVMe_State;

end FS_Handoff_ABI;
