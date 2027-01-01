------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
with CuBit.Messages; use CuBit.Messages;
with CuBit.Block_Devices; use CuBit.Block_Devices;
with CuBit.Block_Ring_Client;
with Partition_Tables; use Partition_Tables;
with CuBit.Shared_Copies;

package body Fs_Partitions is
   package Copies is new CuBit.Shared_Copies (Positive, Unsigned_8, Bytes);

   Describe_Words : constant := 4;

   --  MBR partition types of FAT32 (CHS and LBA addressed).
   FAT32_CHS_Type : constant Unsigned_8 := 16#0B#;
   FAT32_LBA_Type : constant Unsigned_8 := 16#0C#;
   --  An MBR record's boot indicator: 00 or 80, nothing else.
   Not_Active : constant Unsigned_8 := 16#00#;
   Active     : constant Unsigned_8 := 16#80#;

   function Le16 (Block : Sector; At_Byte : Natural) return Unsigned_32 is
     (Unsigned_32 (Block (At_Byte + 1))
      or Shift_Left (Unsigned_32 (Block (At_Byte + 2)), 8));

   function Le32 (Block : Sector; At_Byte : Natural) return Unsigned_64 is
     (Unsigned_64 (Block (At_Byte + 1)) or Shift_Left (Unsigned_64 (Block (At_Byte + 2)), 8)
      or Shift_Left (Unsigned_64 (Block (At_Byte + 3)), 16)
      or Shift_Left (Unsigned_64 (Block (At_Byte + 4)), 24));

   function Volume_At_Zero (Block : Sector; Description : Device_Description) return Boolean is
      Bytes_Per_Sec : constant Unsigned_32 := Le16 (Block, 11);
      Sec_Per_Clus  : constant Unsigned_8  := Block (13 + 1);
      Rsvd_Sec      : constant Unsigned_32 := Le16 (Block, 14);
      Num_FATs      : constant Unsigned_8  := Block (16 + 1);
      Root_Ent_Cnt  : constant Unsigned_32 := Le16 (Block, 17);
      Tot_Sec16     : constant Unsigned_32 := Le16 (Block, 19);
      FAT_Sz16      : constant Unsigned_32 := Le16 (Block, 22);
      Tot_Sec32     : constant Unsigned_64 := Le32 (Block, 32);
      FAT_Sz32      : constant Unsigned_64 := Le32 (Block, 36);
      Root_Clus     : constant Unsigned_64 := Le32 (Block, 44);
      Reserved_Sec  : Unsigned_64;
      Data_Sec      : Unsigned_64;
   begin
      if Block (510 + 1) /= 16#55# or else Block (511 + 1) /= 16#AA# then
         return False;
      end if;
      if Bytes_Per_Sec /= Description.logicalBlockSize
        or else Bytes_Per_Sec not in 512 | 1024 | 2048 | 4096
      then
         return False;
      end if;
      if Sec_Per_Clus = 0 or else (Sec_Per_Clus and (Sec_Per_Clus - 1)) /= 0 then
         return False;
      end if;
      if Rsvd_Sec = 0 or else Num_FATs = 0 or else Root_Ent_Cnt /= 0
        or else Tot_Sec16 /= 0 or else FAT_Sz16 /= 0
        or else FAT_Sz32 = 0 or else Root_Clus < 2
      then
         return False;
      end if;
      if Tot_Sec32 > Description.blockCount then
         return False;
      end if;
      Reserved_Sec := Unsigned_64 (Rsvd_Sec) + Unsigned_64 (Num_FATs) * FAT_Sz32;
      if Tot_Sec32 <= Reserved_Sec then
         return False;
      end if;
      Data_Sec := Tot_Sec32 - Reserved_Sec;
      return Data_Sec / Unsigned_64 (Sec_Per_Clus) >= 65_525;
   end Volume_At_Zero;

   procedure First_Fat_Partition
     (Block : Sector; Description : Device_Description; Window : out Volume_Window) is
   begin
      Window := Whole_Device_Window;
      for Index in 0 .. MBR_Record_Count - 1 loop
         declare
            Base : constant Natural := MBR_Records + Index * MBR_Record_Bytes;
            Flag : constant Unsigned_8 := Block (Base + 1);
            Kind : constant Unsigned_8 := Block (Base + MBR_Type_Offset + 1);
            First : constant Unsigned_64 := Le32 (Block, Base + MBR_First_LBA_Offset);
            Count : constant Unsigned_64 := Le32 (Block, Base + MBR_Size_Offset);
         begin
            if Flag in Not_Active | Active and then Kind in FAT32_CHS_Type | FAT32_LBA_Type
              and then First >= 1 and then Count >= 1 and then First < Description.blockCount
              and then Count <= Description.blockCount - First
            then
               Window := (First => First, Blocks => Count);
               return;
            end if;
         end;
      end loop;
   end First_Fat_Partition;
   GPT_Header_LBA : constant := 1;

   procedure Find_Root
     (Endpoint : CuBit.Handles.Endpoint; Loan : CuBit.Memory_Loans.Buffer;
      Buffer : System.Address; Buffer_Bytes : Unsigned_32;
      Window : out Volume_Window; Result : out Window_Result)
   is
      Description : Device_Description;
      Msg : Message;
      Ignore : MessageTag;
      Ring_Slot : constant Unsigned_32 := CuBit.Block_Ring_Client.Slot_For (Endpoint);
      Read_Buf  : constant System.Address :=
        CuBit.Block_Ring_Client.Read_Buffer_For (Ring_Slot, Buffer);

      --  Count blocks at First into Read_Buf. False: refused or short.
      function Read (First, Count : Unsigned_64) return Boolean is
         Moved     : Unsigned_64;
         OK        : Boolean;
         Timed_Out : Boolean;
      begin
         CuBit.Block_Ring_Client.Transfer
           (Endpoint     => Endpoint,
            Ring_Slot    => Ring_Slot,
            Loan         => Loan,
            Write        => False,
            First_Block  => First,
            Block_Count  => Count,
            Logical_Size => Description.logicalBlockSize,
            Moved        => Moved,
            OK           => OK,
            Timed_Out    => Timed_Out);
         return OK and then not Timed_Out
           and then Moved = Count * Unsigned_64 (Description.logicalBlockSize);
      end Read;
   begin
      Window := Whole_Device_Window;
      Result := Device_Error;
      Msg := (tag => (label => OP_DESCRIBE_DEVICE, length => 0, protocol => 0, ipc => <>,
                      reserved => 0),
              authorityTag => 0, words => [others => 0], senderDomain => <>);
      Ignore := capCall (Endpoint, Msg, Wait_Forever);
      if Msg.tag.label /= REPLY_OK or else Msg.tag.length /= Describe_Words
        or else not Decode_Description (Msg.words (0), Msg.words (1), Msg.words (2), Msg.words (3),
                                        Description)
        or else Buffer_Bytes < Unsigned_32 (Description.logicalBlockSize)
      then
         return;
      end if;
      declare
         Block : constant Natural := Natural (Description.logicalBlockSize);
         Header : GPT_Header;
         Outcome : Header_Result;
      begin
         if not Read (0, 1) then
            return;
         end if;
         --  Every block is decoded from a private copy: the buffer stays
         --  lent to the block driver (SEC-025).
         declare
            Zero_Block : Sector;
         begin
            Copies.Copy_At (Read_Buf, Zero_Block);
            case Classify_MBR (Zero_Block) is
               when Protective_GPT =>
                  null;
               when No_Table =>
                  Result := Whole_Device;
                  return;
               when Legacy_MBR =>
                  --  A FAT32 boot sector at block 0 (an unpartitioned
                  --  stick) is a volume, not a table; otherwise the first
                  --  FAT32 partition (FS-030), as sticks and cards have.
                  if not Volume_At_Zero (Zero_Block, Description) then
                     First_Fat_Partition (Zero_Block, Description, Window);
                  end if;
                  Result := (if Window.Blocks = 0 then Whole_Device else Partition);
                  return;
            end case;
         end;
         if not Read (GPT_Header_LBA, 1) then
            return;
         end if;
         declare
            Header_Block : Bytes (1 .. Block);
         begin
            Copies.Copy_At (Read_Buf, Header_Block);
            Decode_Header (Header_Block, GPT_Header_LBA, Description.blockCount, Header, Outcome);
         end;
         if Outcome /= Header_Valid then
            Result := No_Root_Partition;
            return;
         end if;
         declare
            Array_Bytes : constant Unsigned_64 :=
              Unsigned_64 (Header.Entry_Count) * Unsigned_64 (Header.Entry_Bytes);
            Array_Blocks : constant Unsigned_64 :=
              (Array_Bytes + Unsigned_64 (Block) - 1) / Unsigned_64 (Block);
         begin
            if Array_Blocks * Unsigned_64 (Block) > Unsigned_64 (Buffer_Bytes)
              or else Array_Blocks > Unsigned_64 (Description.maxTransferBlocks)
              or else not Read (Header.Entries_LBA, Array_Blocks)
            then
               Result := (if Array_Blocks * Unsigned_64 (Block) > Unsigned_64 (Buffer_Bytes)
                          then No_Root_Partition else Device_Error);
               return;
            end if;
            declare
               --  One copy for the checksum and the decode: what is checked
               --  is what is decoded (at most the transfer buffer, on the
               --  16 MiB stack).
               Entries : Bytes (1 .. Natural (Array_Bytes));
            begin
               Copies.Copy_At (Read_Buf, Entries);
               if CRC32 (Entries) /= Header.Entries_CRC then
                  Result := No_Root_Partition;
                  return;
               end if;
               for I in 0 .. Natural (Header.Entry_Count) - 1 loop
                  declare
                     Item : constant Partition_Entry :=
                       Decode_Entry (Entries, I * Natural (Header.Entry_Bytes));
                  begin
                     if Item.Kind = Linux_Filesystem and then Entry_In_Range (Header, Item) then
                        Window := (First => Item.First, Blocks => Item.Last - Item.First + 1);
                        Result := Partition;
                        return;
                     end if;
                  end;
               end loop;
               --  No Linux root: the first basic data partition (FAT32 on
               --  a stick or card, FS-030; admission says if it is not).
               for I in 0 .. Natural (Header.Entry_Count) - 1 loop
                  declare
                     Item : constant Partition_Entry :=
                       Decode_Entry (Entries, I * Natural (Header.Entry_Bytes));
                  begin
                     if Item.Kind = Microsoft_Basic_Data and then Entry_In_Range (Header, Item) then
                        Window := (First => Item.First, Blocks => Item.Last - Item.First + 1);
                        Result := Partition;
                        return;
                     end if;
                  end;
               end loop;
            end;
         end;
         Result := No_Root_Partition;
      end;
   end Find_Root;

end Fs_Partitions;
