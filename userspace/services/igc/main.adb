------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  igc.drv: Pure-Ada/SPARK userspace Intel I225/I226 (2.5GbE) wired Ethernet
--  driver (PCI 8086:125B/125C/15F2/15F3).
--
--  Zero firmware blobs required. Launched by devmgr via generic PCI launch
--  (BAR0 128 KiB MMIO, 512 KiB contiguous DMA, 1 MSI-X/MSI vector) and
--  attaches to netstack.svc over CuBit.Net_Link as an Ethernet interface.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System; use System;
with System.Machine_Code;
with System.Storage_Elements; use System.Storage_Elements;

with CuBit.Busy_Poll;
with CuBit.Foundation;
with CuBit.Foundation.Net_Driver;
with CuBit.Foundation.Runtime;
with CuBit.Frame_Rings;
with CuBit.Handles;
with CuBit.Handles.Devices;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Handles.Notifications;
with CuBit.Kernel_ABI;
with CuBit.Launch_Configurations;
with CuBit.Log_Records;
with CuBit.Logging;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Net_Link;
with CuBit.Waits;
with IGC_HW;
with Launch_Configuration;
with Startup;

procedure Main is
   package LC     renames Launch_Configuration;
   package HW     renames IGC_HW;
   package NL     renames CuBit.Net_Link;
   package Frames renames CuBit.Frame_Rings;
   package FR     renames Frames.Rings;
   package HIPC   renames CuBit.Handles.IPC;
   package N      renames CuBit.Handles.Notifications;

   use type LC.Interrupt_Delivery;
   use type N.ABI.Outcome;
   use type NL.Link_Condition;
   use type FR.Index;

   Registers_Virtual_Base : constant Unsigned_64 := 16#6000_0000_0000#;
   Page_Bytes             : constant Unsigned_64 := 4_096;
   Ethernet_MTU           : constant := 1_500;
   REPLY_OK               : constant Unsigned_32 := CuBit.Kernel_ABI.Reply_OK;

   Log : CuBit.Logging.Publisher := CuBit.Logging.Bound_To (Startup.Logstore);

   Reg_Base      : Unsigned_64 := 0;
   DMA_Virt      : Unsigned_64 := 0;
   DMA_Phys      : Unsigned_64 := 0;
   Use_MSIX      : Boolean := False;

   MAC           : HW.MAC_Bytes := [others => 0];
   TX_Ring       : HW.TX_Ring_State;
   RX_Ring       : HW.RX_Ring_State;
   Current_Link  : HW.Link_Info;

   --  Netstack frame grant state (CuBit.Net_Link / CuBit.Frame_Rings).
   Grant_Base      : System.Address := System.Null_Address;
   Netstack_Waker  : N.Waker := N.No_Waker;
   If_Handle       : NL.Interface_Handle;
   Link_Gen        : NL.Generation := NL.Never_Reported;
   Rung_Epoch      : Unsigned_32 := 0;
   TX_Wake_Epoch   : Unsigned_32 := 0;
   RX_Prod         : FR.Producer := FR.New_Producer;
   TX_Cons         : FR.Consumer := FR.New_Consumer;
   RX_Delivered    : Unsigned_64 := 0;
   TX_Sent         : Unsigned_64 := 0;
   RX_Dropped      : Unsigned_64 := 0;
   IRQ_Count       : Unsigned_64 := 0;

   ---------------------------------------------------------------------------
   --  Logging & formatting helpers
   ---------------------------------------------------------------------------
   function Hex_Digit (V : Unsigned_8) return Character is
      Digits_Str : constant String := "0123456789ABCDEF";
   begin
      return Digits_Str (Natural (V and 16#0F#) + 1);
   end Hex_Digit;

   function Hex (Val : Unsigned_64; Width : Positive := 8) return String is
      Buf : String (1 .. Width);
      V   : Unsigned_64 := Val;
   begin
      for I in reverse Buf'Range loop
         Buf (I) := Hex_Digit (Unsigned_8 (V and 16#0F#));
         V := Shift_Right (V, 4);
      end loop;
      return "0x" & Buf;
   end Hex;

   function Dec (Val : Unsigned_64) return String is
      Buf : String (1 .. 20);
      Pos : Natural := Buf'Last;
      V   : Unsigned_64 := Val;
   begin
      if V = 0 then
         return "0";
      end if;
      while V > 0 loop
         Buf (Pos) := Character'Val (Character'Pos ('0') + Natural (V mod 10));
         V := V / 10;
         Pos := Pos - 1;
      end loop;
      return Buf (Pos + 1 .. Buf'Last);
   end Dec;

   function MAC_String (M : HW.MAC_Bytes) return String is
      S : String (1 .. 17) := "00:00:00:00:00:00";
   begin
      for I in M'Range loop
         S (I * 3 + 1) := Hex_Digit (Shift_Right (M (I), 4));
         S (I * 3 + 2) := Hex_Digit (M (I));
      end loop;
      return S;
   end MAC_String;

   procedure Emit_Log (Text : String; Warning : Boolean := False) is
      Made : constant CuBit.Log_Records.Decoded := CuBit.Log_Records.Make
        ("igc: " & Text,
         (if Warning then CuBit.Log_Records.Warning else CuBit.Log_Records.Information));
      Submitted : Boolean;
   begin
      if Made.Success then
         CuBit.Logging.Emit (Log, Made.Value, Submitted);
      end if;
      pragma Unreferenced (Submitted);
   end Emit_Log;

   ---------------------------------------------------------------------------
   --  MMIO & DMA helpers
   ---------------------------------------------------------------------------
   procedure MFence is
   begin
      System.Machine_Code.Asm ("mfence", Clobber => "memory", Volatile => True);
   end MFence;

   procedure Compiler_Barrier is
   begin
      System.Machine_Code.Asm ("", Clobber => "memory", Volatile => True);
   end Compiler_Barrier;

   function Read_Reg (Offset : Unsigned_32) return Unsigned_32 is
      Reg : Unsigned_32 with Import, Volatile,
        Address => To_Address (Integer_Address (Reg_Base + Unsigned_64 (Offset)));
   begin
      return Reg;
   end Read_Reg;

   procedure Write_Reg (Offset : Unsigned_32; Value : Unsigned_32) is
      Reg : Unsigned_32 with Import, Volatile,
        Address => To_Address (Integer_Address (Reg_Base + Unsigned_64 (Offset)));
   begin
      Reg := Value;
   end Write_Reg;

   procedure Flush_Write is
      Ignored : constant Unsigned_32 := Read_Reg (HW.Reg_STATUS);
      pragma Unreferenced (Ignored);
   begin
      null;
   end Flush_Write;

   function Read_DMA_U32 (Offset : Unsigned_64) return Unsigned_32 is
      Cell : Unsigned_32 with Import, Volatile,
        Address => To_Address (Integer_Address (DMA_Virt + Offset));
   begin
      return Cell;
   end Read_DMA_U32;

   procedure Write_DMA_U32 (Offset : Unsigned_64; Value : Unsigned_32) is
      Cell : Unsigned_32 with Import, Volatile,
        Address => To_Address (Integer_Address (DMA_Virt + Offset));
   begin
      Cell := Value;
   end Write_DMA_U32;

   procedure Write_RX_Desc (Slot : HW.Ring_Index; Words : HW.Desc_Words) is
      Base : constant Unsigned_64 := HW.RX_Ring_Offset + Unsigned_64 (Slot) * HW.Desc_Bytes;
   begin
      Write_DMA_U32 (Base + 0, Words (0));
      Write_DMA_U32 (Base + 4, Words (1));
      Write_DMA_U32 (Base + 8, Words (2));
      Write_DMA_U32 (Base + 12, Words (3));
   end Write_RX_Desc;

   procedure Write_TX_Desc (Slot : HW.Ring_Index; Words : HW.Desc_Words) is
      Base : constant Unsigned_64 := HW.TX_Ring_Offset + Unsigned_64 (Slot) * HW.Desc_Bytes;
   begin
      Write_DMA_U32 (Base + 0, Words (0));
      Write_DMA_U32 (Base + 4, Words (1));
      Write_DMA_U32 (Base + 8, Words (2));
      Compiler_Barrier;
      Write_DMA_U32 (Base + 12, Words (3));
   end Write_TX_Desc;

   ---------------------------------------------------------------------------
   --  CuBit.Net_Link & CuBit.Frame_Rings bridge
   ---------------------------------------------------------------------------
   function Is_Attached return Boolean is (Grant_Base /= System.Null_Address);

   function Load_Grant (Offset : Natural) return Unsigned_32 is
      Cell : Unsigned_32 with Import, Volatile,
        Address => Grant_Base + Storage_Offset (Offset);
   begin
      return Cell;
   end Load_Grant;

   procedure Store_Grant (Offset : Natural; Value : Unsigned_32) is
      Cell : Unsigned_32 with Import, Volatile,
        Address => Grant_Base + Storage_Offset (Offset);
   begin
      Cell := Value;
   end Store_Grant;

   procedure Ring_Netstack is
      Epoch  : Unsigned_32;
      Ignore : Unsigned_64;
      pragma Unreferenced (Ignore);
   begin
      if not Is_Attached then
         return;
      end if;
      MFence;
      Epoch := Load_Grant (Frames.Receive_Header_At + Frames.Wake_At);
      if Epoch /= 0 and then Epoch /= Rung_Epoch then
         Rung_Epoch := Epoch;
         if N.Valid (Netstack_Waker) then
            Ignore := N.Wake (Netstack_Waker);
         end if;
      end if;
   end Ring_Netstack;

   procedure Publish_Link (Info : HW.Link_Info) is
      State : constant NL.Link_State :=
        (if Info.Up then
           (Condition => NL.Up,
            Detail    => (Kind => NL.Ethernet, Speed => NL.Speed_Mbps (Info.Speed_Mbps)))
         else
           (Condition => NL.Down, Reason => NL.No_Carrier));
      Report : constant NL.Report_Words := NL.Encode (State);
   begin
      if not Is_Attached then
         return;
      end if;
      Link_Gen := NL.Begin_Write (Link_Gen);
      Store_Grant (Frames.Link_Word_At (Frames.Link_Generation_Word), Link_Gen);
      Compiler_Barrier;
      for W in NL.Report_Index loop
         Store_Grant (Frames.Link_Word_At (W), Report (W));
      end loop;
      Compiler_Barrier;
      Link_Gen := NL.End_Write (Link_Gen);
      Store_Grant (Frames.Link_Word_At (Frames.Link_Generation_Word), Link_Gen);
      Ring_Netstack;
   end Publish_Link;

   function Attach_Netstack (Location : NL.PCI_Location) return Boolean is
      Addr    : constant NL.Hardware_Address := [for I in NL.Octet_Index => MAC (I)];
      Req     : constant NL.Attach_Request :=
        (Kind     => NL.Ethernet,
         Address  => Addr,
         Size     => Ethernet_MTU,
         Offload  => NL.No_Offloads,
         Identity => (Kind => NL.PCI_Function, Location => Location));
      Words   : constant NL.Words3 := NL.Encode (Req);
      Call    : Message :=
        (tag          => (label    => NL.Label (NL.Attach),
                          length   => Unsigned_8 (NL.Request_Words (NL.Attach)),
                          protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0,
         words        => [0 => Words (0), 1 => Words (1), 2 => Words (2), others => 0],
         senderDomain => <>);
      Own_Waker    : N.Waker := N.No_Waker;
      Waker_Out    : N.ABI.Outcome;
      Result       : HIPC.Call_Result;
      Answer       : MessageTag;
      Frame_Mem    : CuBit.Handles.Memory_Objects.Memory := CuBit.Handles.Memory_Objects.No_Memory;
      Mem_Carried  : HIPC.Carried;
      Has_Mem      : Boolean := False;
      Mapped       : System.Address := System.Null_Address;
      Mapped_Bytes : Unsigned_64 := 0;
      OK           : Boolean := False;
      Ignore_B     : Boolean;
      pragma Unreferenced (Ignore_B);
   begin
      if not Startup.Netstack.Present then
         Emit_Log ("netstack endpoint absent; running standalone", Warning => True);
         return False;
      end if;

      Waker_Out := N.Mint_Thread_Waker (Badge => 2, Grant => False, Result => Own_Waker);
      if Waker_Out = N.ABI.Ok then
         Result := HIPC.Call_With
           (Startup.Netstack.Value, Call, Wait_Forever,
            [1 => HIPC.Moved (Own_Waker)], Capacity => 2);
         if not Result.Sent_Taken then
            Ignore_B := N.Close (Own_Waker);
         end if;
      else
         Result := HIPC.Call_With
           (Startup.Netstack.Value, Call, Wait_Forever,
            HIPC.Sent_Handles'(1 .. 0 => <>), Capacity => 2);
      end if;

      Answer := (if Result.Answered then Result.Tag else NULL_TAG);
      if Answer.label /= REPLY_OK or else not NL.Valid_Handle_Word (Call.words (0)) then
         for K in 1 .. Result.Received.Count loop
            declare
               Ignored : constant HIPC.Close_Result :=
                 HIPC.Close (HIPC.Carried_At (Result.Received, K));
               pragma Unreferenced (Ignored);
            begin
               null;
            end;
         end loop;
         Emit_Log ("netstack Attach refused label=" & Hex (Unsigned_64 (Answer.label), 4),
                   Warning => True);
         return False;
      end if;

      for K in 1 .. Result.Received.Count loop
         declare
            Carried : constant HIPC.Carried := HIPC.Carried_At (Result.Received, K);
            Taken   : constant HIPC.Accepted_Waker := HIPC.Accept_Waker (Carried);
         begin
            if Taken.OK and then not N.Valid (Netstack_Waker) then
               Netstack_Waker := Taken.Value;
            elsif not Has_Mem then
               Mem_Carried := Carried;
               Has_Mem := True;
            else
               declare
                  Ignored : constant HIPC.Close_Result := HIPC.Close (Carried);
                  pragma Unreferenced (Ignored);
               begin
                  null;
               end;
            end if;
         end;
      end loop;

      if not Has_Mem then
         Emit_Log ("netstack Attach returned no frame grant", Warning => True);
         return False;
      end if;

      If_Handle := NL.Handle_Of (Call.words (0));
      CuBit.Memory_Loans.Map_Carried
        (Mem_Carried, Frames.Grant_Bytes, Writable => True,
         Mem => Frame_Mem, Base => Mapped, Mapped_Bytes => Mapped_Bytes, OK => OK);
      pragma Unreferenced (Frame_Mem, Mapped_Bytes);
      if not OK then
         Emit_Log ("failed to map netstack frame grant", Warning => True);
         return False;
      end if;

      Grant_Base := Mapped;
      declare
         Name : constant NL.Interface_Name := NL.Name_Of (Req.Identity, Addr);
      begin
         Emit_Log ("attached to netstack as " & Name.Text (1 .. Name.Length) &
                   " slot=" & Dec (Unsigned_64 (If_Handle.Slot)) &
                   " mac=" & MAC_String (MAC));
      end;
      return True;
   end Attach_Netstack;

   ---------------------------------------------------------------------------
   --  Hardware Reset, Ring Setup & Interrupt Arming (Intel I225/I226)
   ---------------------------------------------------------------------------
   procedure Arm_Hardware_Interrupts is
   begin
      if Use_MSIX then
         Write_Reg (HW.Reg_EIMS, 16#0000_0001#);
      else
         Write_Reg (HW.Reg_IMS, HW.IMS_Enable_MSI);
      end if;
   end Arm_Hardware_Interrupts;

   function Init_Hardware return Boolean is
      Ctrl     : Unsigned_32;
      Ctrl_Ext : Unsigned_32;
      Auto_RD  : Boolean := False;
      RAL, RAH : Unsigned_32;
   begin
      --  1. Mask all interrupts and stop RX/TX before global reset.
      Write_Reg (HW.Reg_IMC, 16#FFFF_FFFF#);
      Write_Reg (HW.Reg_EIMC, 16#FFFF_FFFF#);
      Write_Reg (HW.Reg_RCTL, 0);
      Write_Reg (HW.Reg_TCTL, HW.TCTL_PSP);
      Write_Reg (HW.Reg_RXDCTL0, 0);
      Write_Reg (HW.Reg_TXDCTL0, 0);
      Flush_Write;
      CuBit.Waits.Sleep_For (10);

      --  2. Issue global MAC reset and wait for NVM auto-read completion.
      Ctrl := Read_Reg (HW.Reg_CTRL);
      Write_Reg (HW.Reg_CTRL, Ctrl or HW.CTRL_RST);
      Flush_Write;
      CuBit.Waits.Sleep_For (5);

      for Poll in 1 .. 50 loop
         if (Read_Reg (HW.Reg_EECD) and HW.EECD_AUTO_RD) /= 0 then
            Auto_RD := True;
            exit;
         end if;
         CuBit.Waits.Sleep_For (1);
      end loop;
      if not Auto_RD then
         Emit_Log ("EECD.AUTO_RD timeout after reset (continuing)", Warning => True);
      end if;

      --  3. Re-mask interrupts and clear stale causes.
      Write_Reg (HW.Reg_IMC, 16#FFFF_FFFF#);
      Write_Reg (HW.Reg_EIMC, 16#FFFF_FFFF#);
      declare
         Cleared_ICR  : constant Unsigned_32 := Read_Reg (HW.Reg_ICR);
         Cleared_EICR : constant Unsigned_32 := Read_Reg (HW.Reg_EICR);
         pragma Unreferenced (Cleared_ICR, Cleared_EICR);
      begin
         null;
      end;

      --  4. Signal driver loaded to firmware & enable copper auto-neg link up.
      Ctrl_Ext := Read_Reg (HW.Reg_CTRL_EXT);
      Write_Reg (HW.Reg_CTRL_EXT, Ctrl_Ext or HW.CTRL_EXT_DRV_LOAD);

      Ctrl := Read_Reg (HW.Reg_CTRL);
      Ctrl := (Ctrl and not (HW.CTRL_FRCSPD or HW.CTRL_FRCDPX)) or HW.CTRL_SLU;
      Write_Reg (HW.Reg_CTRL, Ctrl);
      Flush_Write;

      --  5. Read factory MAC from RAL0/RAH0 (loaded by NVM auto-read) and
      --     verify Address Valid bit is set.
      RAL := Read_Reg (HW.Reg_RAL0);
      RAH := Read_Reg (HW.Reg_RAH0);
      MAC := HW.Decode_MAC (RAL, RAH);
      if not HW.Is_Assignable_MAC (MAC) then
         Emit_Log ("invalid factory MAC ral=" & Hex (Unsigned_64 (RAL), 8) &
                   " rah=" & Hex (Unsigned_64 (RAH), 8), Warning => True);
         return False;
      end if;
      Write_Reg (HW.Reg_RAL0, RAL);
      Write_Reg (HW.Reg_RAH0, (RAH and 16#0000_FFFF#) or HW.RAH_AV);

      --  6. Clear multicast table, disable RSS (single queue 0) & RX checksum offload.
      for I in 0 .. HW.MTA_Entries - 1 loop
         Write_Reg (HW.Reg_MTA_Base + Unsigned_32 (I) * 4, 0);
      end loop;
      Write_Reg (HW.Reg_MRQC, 0);
      Write_Reg (HW.Reg_RXCSUM, 0);
      Write_Reg (HW.Reg_RLPML, 2_048);

      --  7. Zero DMA descriptor rings and populate all 64 RX descriptors.
      for W in 0 .. (HW.Ring_Bytes / 4) - 1 loop
         Write_DMA_U32 (HW.RX_Ring_Offset + Unsigned_64 (W) * 4, 0);
         Write_DMA_U32 (HW.TX_Ring_Offset + Unsigned_64 (W) * 4, 0);
      end loop;
      for Slot in HW.Ring_Index loop
         Write_RX_Desc (Slot, HW.Build_Adv_RX_Desc (DMA_Phys + HW.RX_Buf_Offset (Slot)));
      end loop;
      MFence;

      --  8. Configure RX Queue 0 (Advanced 1-buffer, 2 KiB buffers).
      Write_Reg (HW.Reg_RXDCTL0, 0);
      Flush_Write;
      Write_Reg (HW.Reg_RDBAL0, Unsigned_32 ((DMA_Phys + HW.RX_Ring_Offset) and 16#FFFF_FFFF#));
      Write_Reg (HW.Reg_RDBAH0, Unsigned_32 (Shift_Right (DMA_Phys + HW.RX_Ring_Offset, 32)));
      Write_Reg (HW.Reg_RDLEN0, HW.Ring_Bytes);
      Write_Reg (HW.Reg_SRRCTL0, HW.SRRCTL_2K_Adv_OneBuf);
      Write_Reg (HW.Reg_RDH0, 0);
      Write_Reg (HW.Reg_RDT0, 0);
      Write_Reg (HW.Reg_RXDCTL0, HW.RXDCTL_Enable_Value);
      Flush_Write;
      for Poll in 1 .. 20 loop
         exit when (Read_Reg (HW.Reg_RXDCTL0) and HW.RXDCTL_QUEUE_ENABLE) /= 0;
         CuBit.Waits.Sleep_For (1);
      end loop;
      Write_Reg (HW.Reg_RCTL, HW.RCTL_Enable_Value);
      Flush_Write;
      RX_Ring := (Next_Clean => 0, Tail => HW.Ring_Size - 1);
      Write_Reg (HW.Reg_RDT0, Unsigned_32 (RX_Ring.Tail));

      --  9. Configure TX Queue 0 (Advanced data descriptors, WTHRESH=1).
      Write_Reg (HW.Reg_TXDCTL0, 0);
      Flush_Write;
      Write_Reg (HW.Reg_TDBAL0, Unsigned_32 ((DMA_Phys + HW.TX_Ring_Offset) and 16#FFFF_FFFF#));
      Write_Reg (HW.Reg_TDBAH0, Unsigned_32 (Shift_Right (DMA_Phys + HW.TX_Ring_Offset, 32)));
      Write_Reg (HW.Reg_TDLEN0, HW.Ring_Bytes);
      Write_Reg (HW.Reg_TDH0, 0);
      Write_Reg (HW.Reg_TDT0, 0);
      Write_Reg (HW.Reg_TIPG, HW.TIPG_Default);
      Write_Reg (HW.Reg_TCTL, HW.TCTL_Enable_Value);
      Write_Reg (HW.Reg_TXDCTL0, HW.TXDCTL_Enable_Value);
      Flush_Write;
      for Poll in 1 .. 20 loop
         exit when (Read_Reg (HW.Reg_TXDCTL0) and HW.TXDCTL_QUEUE_ENABLE) /= 0;
         CuBit.Waits.Sleep_For (1);
      end loop;
      TX_Ring := (Next_Submit => 0, Next_Clean => 0, In_Flight => 0);

      --  10. Configure MSI-X or MSI interrupt routing (vector 0, zero ITR coalescing).
      if Use_MSIX then
         Write_Reg (HW.Reg_GPIE, HW.GPIE_MSIX_Enable);
         Write_Reg (HW.Reg_IVAR0, HW.IVAR0_Q0_Vec0);
         Write_Reg (HW.Reg_IVAR_MISC, HW.IVAR_MISC_Vec0);
         Write_Reg (HW.Reg_EITR0, 0);
         Write_Reg (HW.Reg_EIAC, 16#0000_0001#);
         Write_Reg (HW.Reg_EIAM, 16#0000_0001#);
         Write_Reg (HW.Reg_EIMS, 16#0000_0001#);
         Write_Reg (HW.Reg_IMS, HW.IMS_Enable_MSIX);
      else
         Write_Reg (HW.Reg_GPIE, 0);
         Write_Reg (HW.Reg_IAM, 0);
         Write_Reg (HW.Reg_IMS, HW.IMS_Enable_MSI);
      end if;
      Flush_Write;
      return True;
   end Init_Hardware;

   ---------------------------------------------------------------------------
   --  Packet Path: Reclaim TX, Drain Netstack TX, Drain NIC RX
   ---------------------------------------------------------------------------
   procedure Reclaim_TX is
   begin
      while TX_Ring.In_Flight > 0 loop
         declare
            Base   : constant Unsigned_64 :=
              HW.TX_Ring_Offset + Unsigned_64 (TX_Ring.Next_Clean) * HW.Desc_Bytes;
            Status : constant Unsigned_32 := Read_DMA_U32 (Base + 12);
         begin
            exit when not HW.TX_Desc_Done (Status);
            HW.TX_Complete_One (TX_Ring);
         end;
      end loop;
   end Reclaim_TX;

   function Drain_Netstack_TX return Boolean is
      Sent_Any : Boolean := False;
      OK       : Boolean := False;
      New_Tail : HW.Ring_Index := TX_Ring.Next_Submit;
   begin
      if not Is_Attached then
         return False;
      end if;
      MFence;
      FR.Accept_Produced
        (TX_Cons, FR.Index (Load_Grant (Frames.Transmit_Header_At + Frames.Produced_At)), OK);
      if not OK then
         return False;
      end if;

      while TX_Cons.Available > 0 and then HW.TX_Has_Space (TX_Ring) loop
         declare
            Slot_At : constant Natural := Frames.Transmit_Slot_At (FR.Head_Slot (TX_Cons));
            Size    : constant Unsigned_32 := Load_Grant (Slot_At + Frames.Length_At);
         begin
            if Size in Unsigned_32 (HW.Min_Eth_Frame) .. Unsigned_32 (HW.Max_Eth_Frame) then
               declare
                  Len      : constant HW.Frame_Length := Natural (Size);
                  TX_Slot  : HW.Ring_Index;
                  Buf_Off  : Unsigned_64;
                  type Byte_Arr is array (0 .. Frames.Slot_Bytes - 1) of Unsigned_8;
                  Src : Byte_Arr with Import, Volatile,
                    Address => Grant_Base + Storage_Offset (Slot_At);
               begin
                  HW.TX_Reserve (TX_Ring, TX_Slot, New_Tail);
                  Buf_Off := HW.TX_Buf_Offset (TX_Slot);
                  declare
                     type Buf_Bytes is array (0 .. HW.Buf_Stride - 1) of Unsigned_8;
                     Dst : Buf_Bytes with Import, Volatile,
                       Address => To_Address (Integer_Address (DMA_Virt + Buf_Off));
                  begin
                     for I in 0 .. Len - 1 loop
                        Dst (I) := Src (Frames.Frame_At + I);
                     end loop;
                  end;
                  Write_TX_Desc (TX_Slot, HW.Build_Adv_TX_Desc (DMA_Phys + Buf_Off, Len));
                  TX_Sent  := TX_Sent + 1;
                  Sent_Any := True;
               end;
            end if;
         end;
         FR.Release (TX_Cons);
      end loop;

      if Sent_Any then
         MFence;
         Write_Reg (HW.Reg_TDT0, Unsigned_32 (New_Tail));
      end if;
      Store_Grant (Frames.Transmit_Header_At + Frames.Consumed_At, Unsigned_32 (TX_Cons.Consumed));
      return Sent_Any;
   end Drain_Netstack_TX;

   function Drain_NIC_RX return Boolean is
      Got_Any   : Boolean := False;
      Rearm_Any : Boolean := False;
      Last_Tail : HW.Ring_Index := RX_Ring.Tail;
      Delivered : Boolean := False;
   begin
      for Budget in 1 .. HW.Ring_Size - 1 loop
         declare
            Slot     : constant HW.Ring_Index := RX_Ring.Next_Clean;
            Base     : constant Unsigned_64 := HW.RX_Ring_Offset + Unsigned_64 (Slot) * HW.Desc_Bytes;
            Stat_Err : constant Unsigned_32 := Read_DMA_U32 (Base + 8);
            Len_VLAN : constant Unsigned_32 := Read_DMA_U32 (Base + 12);
            Comp     : constant HW.RX_Completion := HW.Decode_Adv_RX_WB (Stat_Err, Len_VLAN);
            Rearm_At : HW.Ring_Index;
            New_Tail : HW.Ring_Index;
         begin
            exit when not Comp.Ready;
            Got_Any := True;

            if Comp.OK and then Is_Attached then
               declare
                  OK : Boolean := False;
               begin
                  FR.Accept_Consumed
                    (RX_Prod, FR.Index (Load_Grant (Frames.Receive_Header_At + Frames.Consumed_At)), OK);
                  if OK and then FR.Space (RX_Prod) > 0 then
                     declare
                        Slot_At : constant Natural := Frames.Receive_Slot_At (FR.Next_Slot (RX_Prod));
                        Buf_Off : constant Unsigned_64 := HW.RX_Buf_Offset (Slot);
                        type Grant_Bytes is array (0 .. Frames.Slot_Bytes - 1) of Unsigned_8;
                        type Buf_Bytes   is array (0 .. HW.Buf_Stride - 1) of Unsigned_8;
                        Dst : Grant_Bytes with Import, Volatile,
                          Address => Grant_Base + Storage_Offset (Slot_At);
                        Src : Buf_Bytes with Import, Volatile,
                          Address => To_Address (Integer_Address (DMA_Virt + Buf_Off));
                     begin
                        for I in 0 .. Comp.Length - 1 loop
                           Dst (Frames.Frame_At + I) := Src (I);
                        end loop;
                        Store_Grant (Slot_At + Frames.Length_At, Unsigned_32 (Comp.Length));
                        FR.Commit (RX_Prod);
                        RX_Delivered := RX_Delivered + 1;
                        Delivered    := True;
                     end;
                  else
                     RX_Dropped := RX_Dropped + 1;
                  end if;
               end;
            end if;

            --  Immediately re-arm the descriptor for hardware reuse.
            HW.RX_Advance_One (RX_Ring, Rearm_At, New_Tail);
            Write_RX_Desc (Rearm_At, HW.Build_Adv_RX_Desc (DMA_Phys + HW.RX_Buf_Offset (Rearm_At)));
            Last_Tail := New_Tail;
            Rearm_Any := True;
         end;
      end loop;

      if Delivered then
         MFence;
         Store_Grant (Frames.Receive_Header_At + Frames.Produced_At, Unsigned_32 (RX_Prod.Produced));
         Ring_Netstack;
      end if;
      if Rearm_Any then
         MFence;
         Write_Reg (HW.Reg_RDT0, Unsigned_32 (Last_Tail));
      end if;
      return Got_Any;
   end Drain_NIC_RX;

   procedure Check_Link_Status (Force_Log : Boolean := False) is
      Now_Link : constant HW.Link_Info := HW.Decode_Link (Read_Reg (HW.Reg_STATUS));
   begin
      if Force_Log
        or else Now_Link.Up /= Current_Link.Up
        or else Now_Link.Speed_Mbps /= Current_Link.Speed_Mbps
        or else Now_Link.Full_Duplex /= Current_Link.Full_Duplex
      then
         Current_Link := Now_Link;
         if Current_Link.Up then
            Emit_Log ("link UP " & Dec (Unsigned_64 (Current_Link.Speed_Mbps)) &
                      " Mbps " & (if Current_Link.Full_Duplex then "full-duplex" else "half-duplex"));
         else
            Emit_Log ("link DOWN (no carrier)");
         end if;
         Publish_Link (Current_Link);
      end if;
   end Check_Link_Status;

   ---------------------------------------------------------------------------
   --  Startup & Main Event Loop
   ---------------------------------------------------------------------------
   Config        : LC.Generic_PCI_Configuration;
   Config_Valid  : Boolean := False;
   Last_Link_Ms  : Unsigned_64 := 0;
   procedure Probe_IGC
     (Present   : out Boolean;
      IRQ       : out CuBit.Handles.Interrupt;
      IRQ_Count : out Positive)
   is
   begin
      Present := False;
      IRQ := CuBit.Handles.No_Interrupt;
      IRQ_Count := 1;

      CuBit.Launch_Configurations.Get (Config, Config_Valid);
      if not Config_Valid or else Config.Window_Total < 1 then
         Emit_Log ("missing generic PCI launch configuration or BAR0", Warning => True);
         return;
      end if;

      if Config.Windows (1).Bytes < HW.BAR0_Required_Bytes then
         Emit_Log ("BAR0 too small bytes=" & Dec (Config.Windows (1).Bytes), Warning => True);
         return;
      end if;

      if Config.DMA.Bytes < HW.Required_DMA_Bytes or else Config.DMA_Virtual = 0 then
         Emit_Log ("DMA region too small bytes=" & Dec (Config.DMA.Bytes), Warning => True);
         return;
      end if;

      if not CuBit.Handles.Devices.Map_Device
        (Startup.Registers, Config.Windows (1).First, Registers_Virtual_Base,
         HW.BAR0_Required_Bytes / Page_Bytes, Read_Only => False)
      then
         Emit_Log ("failed to map BAR0 MMIO", Warning => True);
         return;
      end if;

      Reg_Base := Registers_Virtual_Base;
      DMA_Virt := Config.DMA_Virtual;
      DMA_Phys := Config.DMA.First;
      Use_MSIX := Config.Delivery = LC.MSI_X and then Config.Vectors > 0;

      Emit_Log ("probe pci=" & Hex (Config.Vendor, 4) & ":" & Hex (Config.Device, 4) &
                " rev=" & Hex (Config.Revision, 2) &
                " bar0=" & Hex (Config.Windows (1).First, 16) &
                " dma=" & Hex (DMA_Phys, 16) & "/" & Dec (Config.DMA.Bytes) &
                " irq=" & (if Use_MSIX then "MSI-X"
                           elsif Config.Delivery = LC.MSI then "MSI"
                           else "polled"));

      if not Init_Hardware then
         return;
      end if;

      if Startup.Device.Present then
         IRQ := Startup.Device.Value;
      end if;

      --  Attach to netstack before Foundation.Driver signals devmgr ready.
      declare
         Attached : constant Boolean := Attach_Netstack (NL.PCI_Location (Config.Location));
         pragma Unreferenced (Attached);
      begin
         null;
      end;

      Check_Link_Status (Force_Log => True);
      Last_Link_Ms  := CuBit.Monotonic.Milliseconds;
      Present := True;
   end Probe_IGC;

   procedure On_IGC_IRQ (Bits : Unsigned_64; Done : in out Boolean) is
      pragma Unreferenced (Done);
      Cause : constant Unsigned_32 :=
        (if Use_MSIX then Read_Reg (HW.Reg_EICR) else Read_Reg (HW.Reg_ICR));
      pragma Unreferenced (Cause);
   begin
      IRQ_Count := IRQ_Count + Bits;
      if Drain_NIC_RX then
         Reclaim_TX;
      end if;
      Check_Link_Status;
      Arm_Hardware_Interrupts;
   end On_IGC_IRQ;

   procedure Poll_IGC_Data_Plane
     (Did_Work : out Boolean;
      Done     : in out Boolean)
   is
      pragma Unreferenced (Done);
      In_Flight_Before : constant Natural := TX_Ring.In_Flight;
   begin
      Did_Work := False;
      Reclaim_TX;
      if TX_Ring.In_Flight /= In_Flight_Before then
         Did_Work := True;
      end if;

      if Drain_Netstack_TX then
         Did_Work := True;
      end if;

      if Drain_NIC_RX then
         Did_Work := True;
         Reclaim_TX;
      end if;
   end Poll_IGC_Data_Plane;

   --  Fast, MMIO-free Poll_While_Busy probe: inspects RX write-back status,
   --  netstack's TX ring, and TX completion descriptors so bursts reclaim
   --  in-flight TX descriptors and drain RX/TX rings inside the 50 us
   --  Poll_While_Busy window without waiting on hardware interrupts.
   function IGC_Quick_Work_Pending return Boolean is
      Rx_Base     : constant Unsigned_64 :=
        HW.RX_Ring_Offset + Unsigned_64 (RX_Ring.Next_Clean) * HW.Desc_Bytes;
      Has_RX      : constant Boolean :=
        (Read_DMA_U32 (Rx_Base + 8) and HW.RXD_STAT_DD) /= 0;
      Has_TX      : constant Boolean :=
        Is_Attached
        and then HW.TX_Has_Space (TX_Ring)
        and then FR.Index (Load_Grant (Frames.Transmit_Header_At + Frames.Produced_At))
                 /= TX_Cons.Consumed;
      Tx_Base     : constant Unsigned_64 :=
        HW.TX_Ring_Offset + Unsigned_64 (TX_Ring.Next_Clean) * HW.Desc_Bytes;
      Has_TX_Done : constant Boolean :=
        TX_Ring.In_Flight > 0
        and then HW.TX_Desc_Done (Read_DMA_U32 (Tx_Base + 12));
   begin
      return Has_RX or else Has_TX or else Has_TX_Done;
   end IGC_Quick_Work_Pending;

   --  NAPI-style sleep-arming (Dekker protocol): once the 50 us Poll_While_Busy
   --  burst window goes quiet, publish a new netstack TX wake epoch, issue
   --  MFence (Full_Barrier), and recheck TX completions and netstack's TX ring.
   --  Only if still idle do we re-arm NIC interrupts and sleep at 0% CPU.
   procedure Arm_IGC_Doorbell_And_Recheck (Work_Found : out Boolean) is
      Tx_Base : constant Unsigned_64 :=
        HW.TX_Ring_Offset + Unsigned_64 (TX_Ring.Next_Clean) * HW.Desc_Bytes;
   begin
      Work_Found := False;
      if TX_Ring.In_Flight > 0
        and then HW.TX_Desc_Done (Read_DMA_U32 (Tx_Base + 12))
      then
         Work_Found := True;
      elsif Is_Attached and then HW.TX_Has_Space (TX_Ring) then
         TX_Wake_Epoch :=
           (if TX_Wake_Epoch = Unsigned_32'Last then 1 else TX_Wake_Epoch + 1);
         Store_Grant (Frames.Transmit_Header_At + Frames.Wake_At, TX_Wake_Epoch);
         MFence;
         if FR.Index (Load_Grant (Frames.Transmit_Header_At + Frames.Produced_At))
            /= TX_Cons.Consumed
         then
            Store_Grant (Frames.Transmit_Header_At + Frames.Wake_At, 0);
            Work_Found := True;
         end if;
      end if;

      if not Work_Found then
         Arm_Hardware_Interrupts;
      end if;
   end Arm_IGC_Doorbell_And_Recheck;

   procedure Slow_Tick_IGC
     (Now  : CuBit.Foundation.Milliseconds;
      Done : in out Boolean)
   is
      pragma Unreferenced (Done);
      Now_Ms : constant Unsigned_64 := Unsigned_64 (Now);
   begin
      if Now_Ms >= Last_Link_Ms + 250 then
         Last_Link_Ms := Now_Ms;
         Check_Link_Status;
      end if;
   end Slow_Tick_IGC;

   function IGC_Needs_Deadline_Clock return Boolean is (True);

   function IGC_Deadline
     (Now : CuBit.Foundation.Milliseconds) return CuBit.Foundation.Milliseconds
   is
      use type CuBit.Foundation.Milliseconds;
   begin
      if Now <= CuBit.Foundation.Milliseconds'Last - 250 then
         return Now + 250;
      end if;
      return CuBit.Foundation.Milliseconds'Last;
   end IGC_Deadline;

   procedure Quiesce_IGC is
   begin
      if Reg_Base /= 0 then
         Write_Reg (HW.Reg_IMC, 16#FFFF_FFFF#);
         Write_Reg (HW.Reg_EIMC, 16#FFFF_FFFF#);
         Flush_Write;
      end if;
   end Quiesce_IGC;

   --  NAPI-style hybrid interrupt-when-idle / poll-when-busy driver loop:
   --  the 50 us Poll_While_Busy window suppresses NIC DMA interrupt storms and
   --  cross-CPU IPIs/syscalls during bursts, then arms doorbells & interrupts
   --  with a full barrier + recheck before sleeping at 0% CPU when idle.
   package IGC_Driver is new CuBit.Foundation.Net_Driver
     (Max_Carried_Handles       => 4,
      Route_Console_To_Logstore => False,
      Poll_While_Busy_Window_Us =>
        CuBit.Foundation.Runtime.Microseconds (CuBit.Busy_Poll.Default_Window_Microseconds),
      Use_Quick_Work_Pending    => True,
      Probe_And_Init            => Probe_IGC,
      On_IRQ                    => On_IGC_IRQ,
      Poll_Data_Plane           => Poll_IGC_Data_Plane,
      Quick_Work_Pending        => IGC_Quick_Work_Pending,
      Arm_Doorbell_And_Recheck  => Arm_IGC_Doorbell_And_Recheck,
      Slow_Tick                 => Slow_Tick_IGC,
      Needs_Deadline_Clock      => IGC_Needs_Deadline_Clock,
      Next_Deadline             => IGC_Deadline,
      Quiesce                   => Quiesce_IGC);
begin
   IGC_Driver.Run (Devmgr => Startup.Device_Manager);
end Main;
