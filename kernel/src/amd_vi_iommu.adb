------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  AMD-Vi (ACPI IVRS) kernel IOMMU driver implementation.
------------------------------------------------------------------------------
pragma Ada_2022;
with System;
with System.Machine_Code;
with System.Storage_Elements; use System.Storage_Elements;

with acpi;
with AMD_VI_Tables;
with BuddyAllocator;
with Device_Memory_Diagnostics;
with Firmware_Tables.IVRS;
with Mem_mgr;
with Spinlocks;
with TextIO; use TextIO;
with Time;
with Virtmem;
with x86;

package body AMD_VI_IOMMU with SPARK_Mode => Off is
   package T  renames AMD_VI_Tables;
   package IV renames Firmware_Tables.IVRS;

   Page_Bytes          : constant Unsigned_64 := 4_096;
   DevTab_Order        : constant := 9; -- 2 MiB = 512 pages = 65,536 x 32-byte DTEs
   DevTab_Pages        : constant := 512;
   DevTab_Bytes        : constant Unsigned_64 := Unsigned_64 (DevTab_Pages) * Page_Bytes;
   Ring_Entries        : constant := 256; -- 4 KiB Command Buffer / Event Log
   Ring_Bytes          : constant Unsigned_64 := Unsigned_64 (Ring_Entries) * 16;
   Pass_Through_Domain : constant Unsigned_16 := 16#FFFE#;
   Blocked_Domain      : constant Unsigned_16 := 16#FFFD#;
   Max_Domains         : constant := 64;

   --  PCI config mechanism #1 for bus/class discovery (display & xHCI pass-through).
   PCI_Config_Address  : constant x86.IOPort := 16#0CF8#;
   PCI_Config_Data     : constant x86.IOPort := 16#0CFC#;

   type Unit_Record is record
      Online       : Boolean     := False;
      MMIO_Phys    : Unsigned_64 := 0;
      MMIO_Virt    : Virtmem.VirtAddress := 0;
      DevTab_Phys  : Unsigned_64 := 0;
      CmdBuf_Phys  : Unsigned_64 := 0;
      EvtLog_Phys  : Unsigned_64 := 0;
      Sem_Phys     : Unsigned_64 := 0;
      Cmd_Tail     : Unsigned_64 := 0; -- byte offset 0 .. Ring_Bytes - 16
      Next_Sem_Val : Unsigned_64 := 1;
   end record;

   type Domain_Record is record
      In_Use      : Boolean     := False;
      Requester   : Unsigned_16 := 0;
      Owner       : Unsigned_64 := 0;
      Root_PT     : Unsigned_64 := 0; -- 4-level AMD v1 I/O page-table root
   end record;

   Units          : array (IV.Unit_Index) of Unit_Record;
   Unit_Total     : Natural := 0;
   Online_Units   : Natural := 0;
   Domains        : array (1 .. Max_Domains) of Domain_Record;
   Display_Pass   : array (Unsigned_16) of Boolean := [others => False];
   XHCI_Pass      : array (Unsigned_16) of Boolean := [others => False];
   Lock           : aliased Spinlocks.Spinlock;
   Lock_Name      : aliased String := "amd-vi";
   Initialized    : Boolean := False;

   function Linear (Phys : Unsigned_64) return System.Address is
     (Virtmem.P2Va (Virtmem.PhysAddress (Phys)));

   procedure Memory_Barrier is
   begin
      System.Machine_Code.Asm ("mfence", Volatile => True, Clobber => "memory");
   end Memory_Barrier;

   function Read_MMIO_64 (U : IV.Unit_Index; Off : Unsigned_64) return Unsigned_64 is
      Val : Unsigned_64 with Import, Volatile,
        Address => To_Address (Integer_Address (Units (U).MMIO_Virt) + Integer_Address (Off));
   begin
      return Val;
   end Read_MMIO_64;

   procedure Write_MMIO_64 (U : IV.Unit_Index; Off : Unsigned_64; Value : Unsigned_64) is
      Reg : Unsigned_64 with Import, Volatile,
        Address => To_Address (Integer_Address (Units (U).MMIO_Virt) + Integer_Address (Off));
   begin
      Reg := Value;
   end Write_MMIO_64;

   procedure Zero_Phys (Phys : Unsigned_64; Bytes : Unsigned_64) is
      type U64_Arr is array (Unsigned_64 range 0 .. (Bytes / 8) - 1) of Unsigned_64;
      Buf : U64_Arr with Import, Address => Linear (Phys);
   begin
      Buf := [others => 0];
      Memory_Barrier;
   end Zero_Phys;

   function Alloc_Zero_Block (Ord : BuddyAllocator.Order; Bytes : Unsigned_64) return Unsigned_64 is
      use type System.Address;
      Virt : System.Address;
      Phys : Unsigned_64;
   begin
      BuddyAllocator.alloc (Ord, Virt);
      if Virt = BuddyAllocator.NO_BLOCK_AVAILABLE then
         return 0;
      end if;
      Phys := Unsigned_64 (Virtmem.V2P (Virtmem.VirtAddress (To_Integer (Virt))));
      Zero_Phys (Phys, Bytes);
      return Phys;
   end Alloc_Zero_Block;

   function Alloc_Zero_Page return Unsigned_64 is
     (Alloc_Zero_Block (0, Page_Bytes));

   function Config_Read_32 (Bus, Dev, Func, Off : Unsigned_8) return Unsigned_32 is
      Addr : constant Unsigned_32 :=
        16#8000_0000#
        or Shift_Left (Unsigned_32 (Bus), 16)
        or Shift_Left (Unsigned_32 (Dev and 16#1F#), 11)
        or Shift_Left (Unsigned_32 (Func and 16#07#), 8)
        or Unsigned_32 (Off and 16#FC#);
      Val  : Unsigned_32;
   begin
      x86.out32 (PCI_Config_Address, Addr);
      x86.in32 (PCI_Config_Data, Val);
      return Val;
   end Config_Read_32;

   procedure Write_DTE (U : IV.Unit_Index; Dev_ID : Unsigned_16; Words : T.DTE_Words) is
      type DTE_Buf is array (0 .. 3) of Unsigned_64;
      Slot_Addr : constant System.Address :=
        Linear (Units (U).DevTab_Phys + Unsigned_64 (Dev_ID) * T.DTE_Bytes);
      DTE : DTE_Buf with Import, Volatile, Address => Slot_Addr;
   begin
      --  Write words 1..3 first, then word 0 (contains V/TV bits) last.
      DTE (1) := Words (1);
      DTE (2) := Words (2);
      DTE (3) := Words (3);
      Memory_Barrier;
      DTE (0) := Words (0);
      Memory_Barrier;
   end Write_DTE;

   procedure Push_Cmd (U : IV.Unit_Index; Cmd : T.Cmd_Words) is
      type Cmd_Buf_Entry is array (0 .. 1) of Unsigned_64;
      Slot : Cmd_Buf_Entry with Import, Volatile,
        Address => Linear (Units (U).CmdBuf_Phys + Units (U).Cmd_Tail);
   begin
      Slot (0) := Cmd (0);
      Slot (1) := Cmd (1);
      Memory_Barrier;
      Units (U).Cmd_Tail := (Units (U).Cmd_Tail + T.Cmd_Bytes) mod Ring_Bytes;
      Write_MMIO_64 (U, T.Reg_Cmd_Buf_Tail, Units (U).Cmd_Tail);
   end Push_Cmd;

   function Flush_And_Wait (U : IV.Unit_Index) return Boolean is
      Target   : constant Unsigned_64 := Units (U).Next_Sem_Val;
      Sem      : Unsigned_64 with Import, Volatile, Address => Linear (Units (U).Sem_Phys);
      Deadline : constant Unsigned_64 := Time.msTicks + 500;
   begin
      Units (U).Next_Sem_Val := Target + 1;
      Push_Cmd (U, T.Build_Completion_Wait (Units (U).Sem_Phys, Target));
      loop
         Memory_Barrier;
         if Sem >= Target then
            return True;
         end if;
         exit when Time.msTicks >= Deadline;
      end loop;
      return False;
   end Flush_And_Wait;

   function Is_IVMD_Covered (Dev_ID : Unsigned_16) return Boolean is
      F : IV.IVRS_Facts renames acpi.ivrsFacts;
   begin
      for I in 1 .. F.Region_Total loop
         declare
            R : IV.IVMD_Region renames F.Regions (I);
         begin
            if R.Unity_Mapped then
               case R.Kind is
                  when IV.IVMD_All_Devices =>
                     return True;
                  when IV.IVMD_Single_Device =>
                     if Dev_ID = R.Device_ID then
                        return True;
                     end if;
                  when IV.IVMD_Device_Range =>
                     if Dev_ID >= R.Device_ID and then Dev_ID <= R.End_Device then
                        return True;
                     end if;
               end case;
            end if;
         end;
      end loop;
      return False;
   end Is_IVMD_Covered;

   procedure Setup
     (Units_Listed      : out Unsigned_64;
      Translating_Units : out Unsigned_64;
      Graphics_Pass     : out Boolean)
   is
      use type acpi.IVRS_Status;
      function mapIOFrame is new Mem_mgr.mapIOFrame (BuddyAllocator.allocFrame);
      F : IV.IVRS_Facts renames acpi.ivrsFacts;
   begin
      Units_Listed      := 0;
      Translating_Units := 0;
      Graphics_Pass     := False;
      if Initialized then
         return;
      end if;
      Initialized := True;
      Spinlocks.Initialize (Lock, Lock_Name'Access);

      if acpi.ivrsStatus /= acpi.IVRS_Accepted or else F.Unit_Total = 0 then
         return;
      end if;

      Unit_Total   := F.Unit_Total;
      Units_Listed := Unsigned_64 (Unit_Total);

      --  Pre-scan PCI buses 0..255 for Display (class 0x03) and xHCI (0C.03.30)
      --  devices that must remain pass-through for UEFI GOP / USB boot handoff.
      XHCI_Pass := [others => False];
      begin
         for Bus in Unsigned_8 range 0 .. 255 loop
            for Dev in Unsigned_8 range 0 .. 31 loop
               declare
                  ID0 : constant Unsigned_32 := Config_Read_32 (Bus, Dev, 0, 0);
               begin
                  if (ID0 and 16#FFFF#) /= 16#FFFF# then
                     declare
                        Hdr  : constant Unsigned_32 := Config_Read_32 (Bus, Dev, 0, 16#0C#);
                        MaxF : constant Unsigned_8 :=
                          (if (Shift_Right (Hdr, 16) and 16#80#) /= 0 then 7 else 0);
                     begin
                        for Func in Unsigned_8 range 0 .. MaxF loop
                           declare
                              ID  : constant Unsigned_32 := Config_Read_32 (Bus, Dev, Func, 0);
                              CC  : constant Unsigned_32 := Config_Read_32 (Bus, Dev, Func, 16#08#);
                              Req : constant Unsigned_16 :=
                                Shift_Left (Unsigned_16 (Bus), 8)
                                or Shift_Left (Unsigned_16 (Dev), 3)
                                or Unsigned_16 (Func);
                              Base_Cls : constant Unsigned_8 := Unsigned_8 (Shift_Right (CC, 24) and 16#FF#);
                              Sub_Cls  : constant Unsigned_8 := Unsigned_8 (Shift_Right (CC, 16) and 16#FF#);
                              Prog_IF  : constant Unsigned_8 := Unsigned_8 (Shift_Right (CC, 8) and 16#FF#);
                           begin
                              if (ID and 16#FFFF#) /= 16#FFFF# then
                                 if Base_Cls = 16#03# then
                                    Display_Pass (Req) := True;
                                    Graphics_Pass      := True;
                                 elsif Base_Cls = 16#0C# and then Sub_Cls = 16#03# and then Prog_IF = 16#30# then
                                    XHCI_Pass (Req) := True;
                                 end if;
                              end if;
                           end;
                        end loop;
                     end;
                  end if;
               end;
            end loop;
         end loop;

         for U in 1 .. Unit_Total loop
            declare
               Base : constant Unsigned_64 := F.Units (U).MMIO_Base;
               Map_OK : Boolean := True;
               DT_Phys, Cmd_Phys, Evt_Phys, Sem_Phys : Unsigned_64;
               Ctrl : Unsigned_64;
            begin
               if F.Units (U).Segment /= 0 or else Base = 0 then
                  goto Next_Unit;
               end if;
               for P in Unsigned_64 range 0 .. 3 loop
                  if not mapIOFrame (Virtmem.PhysAddress (Base + P * Page_Bytes)) then
                     Map_OK := False;
                     exit;
                  end if;
               end loop;
               if not Map_OK then
                  println ("AMD-Vi: failed to map MMIO aperture");
                  goto Next_Unit;
               end if;

               Units (U).MMIO_Phys := Base;
               Units (U).MMIO_Virt := Virtmem.P2V (Virtmem.PhysAddress (Base));

               --  Allocate 2 MiB Device Table (all 256 buses), 4 KiB Command Buffer,
               --  4 KiB Event Log, and 4 KiB Completion Wait semaphore page.
               DT_Phys  := Alloc_Zero_Block (DevTab_Order, DevTab_Bytes);
               Cmd_Phys := Alloc_Zero_Page;
               Evt_Phys := Alloc_Zero_Page;
               Sem_Phys := Alloc_Zero_Page;
               if DT_Phys = 0 or else Cmd_Phys = 0 or else Evt_Phys = 0 or else Sem_Phys = 0 then
                  println ("AMD-Vi: table frame allocation failed");
                  goto Next_Unit;
               end if;

               Units (U).DevTab_Phys  := DT_Phys;
               Units (U).CmdBuf_Phys  := Cmd_Phys;
               Units (U).EvtLog_Phys  := Evt_Phys;
               Units (U).Sem_Phys     := Sem_Phys;
               Units (U).Cmd_Tail     := 0;
               Units (U).Next_Sem_Val := 1;

               --  Initialize all 65,536 DTEs: pass-through for Display, xHCI, and
               --  IVMD unity devices; blocked for all unbound devices.
               declare
                  PT_DTE  : constant T.DTE_Words := T.Encode_DTE_Pass_Through (Pass_Through_Domain);
                  Blk_DTE : constant T.DTE_Words := T.Encode_DTE_Blocked (Blocked_Domain);
               begin
                  for Dev_ID in Unsigned_16 loop
                     if Display_Pass (Dev_ID) or else XHCI_Pass (Dev_ID) or else Is_IVMD_Covered (Dev_ID) then
                        Write_DTE (U, Dev_ID, PT_DTE);
                     else
                        Write_DTE (U, Dev_ID, Blk_DTE);
                     end if;
                  end loop;
               end;

               --  Disable IOMMU cleanly before reprogramming base registers.
               Write_MMIO_64 (U, T.Reg_Control, 0);
               Write_MMIO_64 (U, T.Reg_Exclusion_Base, 0);
               Write_MMIO_64 (U, T.Reg_Exclusion_Limit, 0);
               Write_MMIO_64 (U, T.Reg_Device_Table_Base,
                              T.Encode_Device_Table_Base (DT_Phys, DevTab_Pages));
               Write_MMIO_64 (U, T.Reg_Cmd_Buf_Base, T.Encode_Ring_Base (Cmd_Phys, 8));
               Write_MMIO_64 (U, T.Reg_Event_Log_Base, T.Encode_Ring_Base (Evt_Phys, 8));
               Write_MMIO_64 (U, T.Reg_Cmd_Buf_Head, 0);
               Write_MMIO_64 (U, T.Reg_Cmd_Buf_Tail, 0);
               Write_MMIO_64 (U, T.Reg_Event_Log_Head, 0);
               Write_MMIO_64 (U, T.Reg_Event_Log_Tail, 0);
               Write_MMIO_64 (U, T.Reg_Status, 0);

               --  Enable IOMMU + Command Buffer + Event Log + coherent walks.
               Ctrl := T.Ctrl_IOMMU_En or T.Ctrl_Cmd_Buf_En or T.Ctrl_Event_Log_En
                       or T.Ctrl_HT_Tun_En or T.Ctrl_Pass_PW or T.Ctrl_Res_Pass_PW
                       or T.Ctrl_Coherent;
               Write_MMIO_64 (U, T.Reg_Control, Ctrl);

               --  Flush all caches & verify live command processor via Completion Wait.
               Push_Cmd (U, T.Build_Invalidate_All);
               if Flush_And_Wait (U) then
                  Units (U).Online := True;
                  Online_Units     := Online_Units + 1;
                  print ("AMD-Vi: unit ");
                  print (Integer (U));
                  print (" at ");
                  print (Base);
                  println (" translating (4-level GPUVM/IOVA, display pass-through)");
               else
                  Write_MMIO_64 (U, T.Reg_Control, 0);
                  println ("AMD-Vi: unit completion wait timed out; disabled");
               end if;
               <<Next_Unit>>
            end;
         end loop;
      end;

      Translating_Units := Unsigned_64 (Online_Units);
   end Setup;

   function Active return Boolean is (Online_Units > 0);

   function Walk_And_Map_Page
     (Root_Phys : Unsigned_64;
      Frame     : Unsigned_64;
      Writable  : Boolean;
      Clear     : Boolean) return Boolean
   is
      Cur : Unsigned_64 := Root_Phys;
      type PT_Arr is array (Unsigned_64 range 0 .. 511) of Unsigned_64;
   begin
      --  AMD v1 4-level page table (Level 4 = bits [47:39], L3 = [38:30],
      --  L2 = [29:21], L1 = [20:12]).
      for Level in reverse Positive range 2 .. 4 loop
         declare
            Shift : constant Natural := 12 + (Level - 1) * 9;
            Idx   : constant Unsigned_64 := Shift_Right (Frame, Shift) and 16#1FF#;
            Table : PT_Arr with Import, Volatile, Address => Linear (Cur);
            Ent   : Unsigned_64 := Table (Idx);
            Next  : Unsigned_64;
         begin
            if (Ent and T.PTE_PR_Bit) = 0 then
               if Clear then
                  return True;
               end if;
               Next := Alloc_Zero_Page;
               if Next = 0 then
                  return False;
               end if;
               Ent := T.Encode_IO_PDE (Next, Level - 1);
               Table (Idx) := Ent;
               Memory_Barrier;
            end if;
            Cur := Ent and T.Addr_Mask_52;
         end;
      end loop;

      declare
         Idx   : constant Unsigned_64 := Shift_Right (Frame, 12) and 16#1FF#;
         Leaf  : PT_Arr with Import, Volatile, Address => Linear (Cur);
      begin
         if Clear then
            Leaf (Idx) := 0;
         else
            Leaf (Idx) := T.Encode_IO_PTE (Frame and T.Addr_Mask_52, Readable => True, Writable => Writable);
         end if;
         Memory_Barrier;
      end;
      return True;
   end Walk_And_Map_Page;

   procedure Map_Grant
     (Requester  : Unsigned_16;
      Owner      : Unsigned_64;
      Physical   : Unsigned_64;
      Pages      : Unsigned_64;
      Writable   : Boolean;
      Domain     : out Unsigned_64;
      Mapped     : out Boolean;
      Unconfined : out Boolean)
   is
      Dom_Idx : Natural := 0;
      Fresh   : Boolean := False;
   begin
      Domain     := 0;
      Mapped     := False;
      Unconfined := False;
      if Online_Units = 0 then
         Unconfined := True;
         return;
      end if;
      if Display_Pass (Requester) then
         Unconfined := True;
         return;
      end if;
      if Owner = 0 or else Pages = 0 or else Physical mod Page_Bytes /= 0 then
         return;
      end if;

      Spinlocks.enterCriticalSection (Lock);
      for D in Domains'Range loop
         if Domains (D).In_Use and then Domains (D).Requester = Requester then
            Dom_Idx := D;
            exit;
         end if;
      end loop;

      if Dom_Idx /= 0 then
         if Domains (Dom_Idx).Owner /= 0 and then Domains (Dom_Idx).Owner /= Owner then
            Spinlocks.exitCriticalSection (Lock);
            return;
         end if;
         Domains (Dom_Idx).Owner := Owner;
      else
         for D in Domains'Range loop
            if not Domains (D).In_Use then
               Dom_Idx := D;
               exit;
            end if;
         end loop;
         if Dom_Idx = 0 then
            Spinlocks.exitCriticalSection (Lock);
            return;
         end if;
         declare
            Root : constant Unsigned_64 := Alloc_Zero_Page;
         begin
            if Root = 0 then
               Spinlocks.exitCriticalSection (Lock);
               return;
            end if;
            Domains (Dom_Idx) :=
              (In_Use    => True,
               Requester => Requester,
               Owner     => Owner,
               Root_PT   => Root);
            Fresh := True;
         end;
      end if;

      for P in Unsigned_64 range 0 .. Pages - 1 loop
         if not Walk_And_Map_Page
           (Domains (Dom_Idx).Root_PT, Physical + P * Page_Bytes, Writable, Clear => False)
         then
            Spinlocks.exitCriticalSection (Lock);
            return;
         end if;
      end loop;

      declare
         DTE : constant T.DTE_Words :=
           T.Encode_DTE_Translated (Domains (Dom_Idx).Root_PT, Unsigned_16 (Dom_Idx));
      begin
         for U in 1 .. Unit_Total loop
            if Units (U).Online then
               if Fresh then
                  Write_DTE (U, Requester, DTE);
                  Push_Cmd (U, T.Build_Invalidate_Devtab_Entry (Requester));
               end if;
               Push_Cmd (U, T.Build_Invalidate_IOMMU_Pages (Unsigned_16 (Dom_Idx)));
               if not Flush_And_Wait (U) then
                  Spinlocks.exitCriticalSection (Lock);
                  return;
               end if;
            end if;
         end loop;
      end;

      Spinlocks.exitCriticalSection (Lock);
      Domain := Unsigned_64 (Dom_Idx);
      Mapped := True;
   end Map_Grant;

   procedure Unmap_Grant
     (Domain   : Unsigned_64;
      Physical : Unsigned_64;
      Pages    : Unsigned_64;
      Released : out Boolean)
   is
      All_OK : Boolean := True;
   begin
      Released := False;
      if Online_Units = 0 or else Domain not in 1 .. Unsigned_64 (Max_Domains)
        or else Pages = 0 or else Physical mod Page_Bytes /= 0
      then
         return;
      end if;
      Spinlocks.enterCriticalSection (Lock);
      declare
         D : constant Positive := Positive (Domain);
      begin
         if not Domains (D).In_Use then
            Spinlocks.exitCriticalSection (Lock);
            Released := True;
            return;
         end if;
         for P in Unsigned_64 range 0 .. Pages - 1 loop
            declare
               Ignored : constant Boolean :=
                 Walk_And_Map_Page
                   (Domains (D).Root_PT, Physical + P * Page_Bytes, False, Clear => True);
               pragma Unreferenced (Ignored);
            begin
               null;
            end;
         end loop;
         for U in 1 .. Unit_Total loop
            if Units (U).Online then
               Push_Cmd (U, T.Build_Invalidate_IOMMU_Pages (Unsigned_16 (D)));
               if not Flush_And_Wait (U) then
                  All_OK := False;
               end if;
            end if;
         end loop;
      end;
      Spinlocks.exitCriticalSection (Lock);
      Released := All_OK;
   end Unmap_Grant;

   procedure Release_Owner (Owner : Unsigned_64) is
   begin
      if Owner = 0 or else not Initialized then
         return;
      end if;
      Spinlocks.enterCriticalSection (Lock);
      for D in Domains'Range loop
         if Domains (D).In_Use and then Domains (D).Owner = Owner then
            Domains (D).Owner := 0;
         end if;
      end loop;
      Spinlocks.exitCriticalSection (Lock);
   end Release_Owner;

   procedure Service_Faults is
   begin
      if Online_Units = 0 then
         return;
      end if;
      for U in 1 .. Unit_Total loop
         if Units (U).Online then
            declare
               Head : Unsigned_64 := Read_MMIO_64 (U, T.Reg_Event_Log_Head) and (Ring_Bytes - 16);
               Tail : constant Unsigned_64 :=
                 Read_MMIO_64 (U, T.Reg_Event_Log_Tail) and (Ring_Bytes - 16);
               Count : Natural := 0;
            begin
               while Head /= Tail and then Count < 32 loop
                  declare
                     type Evt_Entry is array (0 .. 1) of Unsigned_64;
                     Slot : constant Evt_Entry with Import, Volatile,
                       Address => Linear (Units (U).EvtLog_Phys + Head);
                     Dec  : constant T.Decoded_Event := T.Decode_Event (Slot (0), Slot (1));
                  begin
                     Device_Memory_Diagnostics.Record_DMA_Fault
                       (Requester => Unsigned_64 (Dec.Device_ID),
                        Address   => Dec.Address,
                        Code      => Unsigned_64 (Dec.Code),
                        Write     => Dec.Is_Write,
                        Unit      => Unsigned_64 (U));
                  end;
                  Head  := (Head + T.Event_Bytes) mod Ring_Bytes;
                  Count := Count + 1;
               end loop;
               if Count > 0 then
                  Write_MMIO_64 (U, T.Reg_Event_Log_Head, Head);
               end if;
            end;
         end if;
      end loop;
   end Service_Faults;
end AMD_VI_IOMMU;
