------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  VirtIO-GPU driver bring-up.
--
--  This is a real modern virtio-pci control-queue path: devmgr discovers the
--  PCI transport capabilities, maps the common/notify/device BAR, allocates
--  DMA, then this driver creates a 2D resource, attaches backing memory,
--  assigns bounded per-output scanout resources, transfers pixels to the host,
--  and flushes the resources. The Desktop, not this driver, chooses a primary.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Barriers;
with CuBit.Foundation;
with CuBit.Foundation.GPU_Driver;
with CuBit.Foundation.Lifecycle;
with CuBit.Foundation.Runtime;
with CuBit.Waits;
with Interfaces; use Interfaces;
with System; use System;
with System.Storage_Elements; use System.Storage_Elements;

with CuBit.Messages; use CuBit.Messages;
with CuBit.Kernel_ABI;
with CuBit.Launch_Configurations;
with Launch_Configuration;
with CuBit.Handles.Memory_Objects;
with Memory_Object_ABI;
with CuBit.Output_Discovery;
with CuBit.Output_Modes;
with CuBit.Monitor_EDID;
with CuBit.Monitor_EDID.Catalog;
with CuBit.Desktop_Messages;
with CuBit.Graphics_Metrics;
with CuBit.Graphics_Metrics_IO;
with CuBit.Display_Protocol;
with CuBit.Display_Planes;
with CuBit.GPU_Plane_Protocol;
with CuBit.Monotonic;
with CuBit.Present_Timing;
with GPU_Test_Policy;
with CuBit.Device_Interrupts;
with Startup;
with CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Notifications;
with CuBit.Handles.Devices;
with Virtio_GPU_Venus;
with Ada.Unchecked_Deallocation;

procedure main is
   use ASCII;
   package OD renames CuBit.Output_Discovery;
   package OM renames CuBit.Output_Modes;
   package VV renames Virtio_GPU_Venus;
   use type VV.Session_Phase;
   use type OM.Mode, OM.Admission, OM.Rate_Choice, OM.DP.Wire_Message;
   package DPL renames CuBit.Display_Planes;
   package GP renames CuBit.GPU_Plane_Protocol;
   use type DPL.Plane_Number;
   scanouts : OD.Catalog;
   package GM renames CuBit.Graphics_Metrics;
   uploads, legacyCopies : GM.Counter;
   uploadReporter, legacyReporter : CuBit.Graphics_Metrics_IO.Reporter;
   metricsAt : Unsigned_64 := 0;

   BAR_VIRT_BASE : constant Unsigned_64 := 16#0000_6000_4000_0000#;
   DMA_BASE      : constant System.Address :=
      To_Address (16#0000_7000_0000_0000#);

   QUEUE_SIZE : constant Natural := 16;
   CTRL_QUEUE : constant Unsigned_16 := 0;
   --  virtio-gpu cursor queue: UPDATE_CURSOR/MOVE_CURSOR, no responses.
   CURSOR_QUEUE : constant Unsigned_16 := 1;

   DESC_OFF  : constant Storage_Offset := 16#0000#;
   AVAIL_OFF : constant Storage_Offset := 16#1000#;
   USED_OFF  : constant Storage_Offset := 16#2000#;
   CMD_OFF   : constant Storage_Offset := 16#3000#;
   RESP_OFF  : constant Storage_Offset := 16#4000#;
   --  Rings and command responses occupy the first 64 KiB. Keep framebuffer
   --  pages separate without wasting almost a MiB of each bounded DMA bank.
   --  Cursor queue rings, its command slots, and one 64x64 ARGB cursor
   --  backing per head, all inside the first 64 KiB of the first bank.
   CURSOR_DESC_OFF  : constant Storage_Offset := 16#5000#;
   CURSOR_AVAIL_OFF : constant Storage_Offset := 16#5400#;
   CURSOR_USED_OFF  : constant Storage_Offset := 16#5800#;
   CURSOR_CMD_OFF   : constant Storage_Offset := 16#5C00#;
   CURSOR_CMD_STRIDE : constant Storage_Offset := 64;
   CURSOR_IMAGE_OFF : constant Storage_Offset := 16#6000#;
   CURSOR_EXTENT : constant := 64;
   CURSOR_PITCH : constant := CURSOR_EXTENT * 4;
   CURSOR_IMAGE_BYTES : constant := CURSOR_PITCH * CURSOR_EXTENT;
   FB0_OFF   : constant Storage_Offset := 16#10000#;
   pragma Compile_Time_Error
     (CURSOR_CMD_OFF + 16 * CURSOR_CMD_STRIDE > CURSOR_IMAGE_OFF or else
      CURSOR_IMAGE_OFF + 2 * CURSOR_IMAGE_BYTES > FB0_OFF,
      "cursor queue and backing overlap other DMA regions");
   --  One DMA bank per head: 32 MiB, or 16 MiB on a machine without that
   --  much contiguous memory (devmgr decides; read from the DMA capability
   --  at startup). After the first bank's 64 KiB of rings, each head holds
   --  Scanout_Buffers scanout buffers of bufferCapacity bytes at fixed
   --  offsets, so a mode change never moves a buffer: up to 1920x1080 (32
   --  MiB banks) or 1280x1024 (16 MiB) at 32 bits per pixel. Three, so a
   --  compositor composing into them (UI-020, buffers lent by display.svc)
   --  has one on screen, one armed and one to write.
   Scanout_Buffers : constant := 3;
   LARGE_BANK_BYTES : constant Storage_Offset := 16#2000000#;
   SMALL_BANK_BYTES : constant Storage_Offset := 16#1000000#;
   bankBytes : Storage_Offset := SMALL_BANK_BYTES;
   PAGE_BYTES : constant := 4096;

   package EDID renames CuBit.Monitor_EDID;
   use type EDID.Decode_Status;
   FALLBACK_WIDTH : constant EDID.Extent := 1024;
   FALLBACK_HEIGHT : constant EDID.Extent := 768;
   function bufferCapacity return Storage_Offset is
     ((bankBytes - FB0_OFF) / Scanout_Buffers / PAGE_BYTES * PAGE_BYTES);
   --  The smallest mode the desktop is laid out for; hosts asking for less
   --  (a tiny window) get this, scaled by the host.
   MINIMUM_MODE : constant OM.Mode := (800, 600);
   pragma Compile_Time_Error
     (Storage_Offset ((FALLBACK_WIDTH * FALLBACK_HEIGHT * 4 + 4095) / 4096 * 4096) >
        (SMALL_BANK_BYTES - FB0_OFF) / Scanout_Buffers,
      "Fallback GPU scanout buffers exceed their owned DMA bank");
   edidSupported : Boolean := False;
   venusFeaturesOk : Boolean := False;
   venusEnabled : Boolean := False;
   venusRenderCtrlArmed : Boolean := False;
   venusState : VV.State;
   venusDmaPhys : Unsigned_64 := 0;
   venusDmaVirt : Unsigned_64 := 0;
   venusSubmitMem : array (VV.Session_Slot) of CuBit.Handles.Memory_Objects.Memory :=
     [others => CuBit.Handles.Memory_Objects.No_Memory];
   VENUS_SYNC_DESC_ID      : constant Natural := 6;
   BOOT_SYNC_DESC_ID       : constant Natural := 14;
   VENUS_SYNC_CMD_OFF      : constant Storage_Offset := 16#00000#;
   VENUS_SYNC_RESP_OFF     : constant Storage_Offset := 16#12000#;
   VENUS_ASYNC_BASE_OFF    : constant Storage_Offset := 16#20000#;
   VENUS_ASYNC_SLOT_STRIDE : constant Storage_Offset := 16#12000#;
   VENUS_ASYNC_RESP_REL    : constant Storage_Offset := 16#11000#;
   VENUS_SUBMIT_BUF_BASE   : constant Storage_Offset := 16#100000#;
   venusSyncBusy : Boolean := False;
   venusSyncDone : Boolean := False;
   venusSyncRespLen : Unsigned_32 := 0;
   bootSyncDone : Boolean := False;
   bootSyncRespLen : Unsigned_32 := 0;
   venusNextFence : Unsigned_64 := 1;
   type Venus_Async_Slot is record
      Busy     : Boolean := False;
      Session  : Natural := 0;
      Ring_Idx : Natural := 0;
      Fence    : Unsigned_64 := 0;
   end record;
   venusAsync : array (0 .. 2) of Venus_Async_Slot;

   VIRTIO_STATUS_ACKNOWLEDGE : constant Unsigned_8 := 1;
   VIRTIO_STATUS_DRIVER      : constant Unsigned_8 := 2;
   VIRTIO_STATUS_DRIVER_OK   : constant Unsigned_8 := 4;
   VIRTIO_STATUS_FEATURES_OK : constant Unsigned_8 := 8;
   VIRTIO_STATUS_FAILED      : constant Unsigned_8 := 128;

   REG_DEVICE_FEATURE_SELECT : constant Unsigned_64 := 0;
   REG_DEVICE_FEATURE        : constant Unsigned_64 := 4;
   REG_DRIVER_FEATURE_SELECT : constant Unsigned_64 := 8;
   REG_DRIVER_FEATURE        : constant Unsigned_64 := 12;
   REG_CONFIG_MSIX_VECTOR    : constant Unsigned_64 := 16;
   REG_NUM_QUEUES            : constant Unsigned_64 := 18;
   REG_DEVICE_STATUS         : constant Unsigned_64 := 20;
   REG_QUEUE_SELECT          : constant Unsigned_64 := 22;
   REG_QUEUE_SIZE            : constant Unsigned_64 := 24;
   REG_QUEUE_MSIX_VECTOR     : constant Unsigned_64 := 26;
   REG_QUEUE_ENABLE          : constant Unsigned_64 := 28;
   REG_QUEUE_NOTIFY_OFF      : constant Unsigned_64 := 30;
   REG_QUEUE_DESC            : constant Unsigned_64 := 32;
   REG_QUEUE_DRIVER          : constant Unsigned_64 := 40;
   REG_QUEUE_DEVICE          : constant Unsigned_64 := 48;

   VRING_DESC_F_NEXT  : constant Unsigned_16 := 1;
   VRING_DESC_F_WRITE : constant Unsigned_16 := 2;

   CMD_GET_DISPLAY_INFO    : constant Unsigned_32 := 16#0100#;
   CMD_RESOURCE_CREATE_2D  : constant Unsigned_32 := 16#0101#;
   CMD_SET_SCANOUT         : constant Unsigned_32 := 16#0103#;
   CMD_RESOURCE_FLUSH      : constant Unsigned_32 := 16#0104#;
   CMD_TRANSFER_TO_HOST_2D : constant Unsigned_32 := 16#0105#;
   CMD_RESOURCE_ATTACH     : constant Unsigned_32 := 16#0106#;
   CMD_GET_EDID            : constant Unsigned_32 := 16#010A#;
   CMD_UPDATE_CURSOR       : constant Unsigned_32 := 16#0300#;
   CMD_MOVE_CURSOR         : constant Unsigned_32 := 16#0301#;

   RESP_OK_NODATA       : constant Unsigned_32 := 16#1100#;
   RESP_OK_DISPLAY_INFO : constant Unsigned_32 := 16#1101#;
   RESP_OK_EDID         : constant Unsigned_32 := 16#1104#;
   --  GET_DISPLAY_INFO has sixteen fixed-size entries, independent of how
   --  many outputs are currently connected. Discovery is not modesetting.
   type Scanout_Number is range 0 .. 15;
   DISPLAY_ENTRY_BYTES : constant Storage_Offset := 24;
   DISPLAY_HEADER_BYTES : constant Storage_Offset := 24;

   OP_GPU_GET_INFO      : constant Unsigned_32 := 16#0A00#;
   OP_GPU_CLEAR         : constant Unsigned_32 := 16#0A03#;
   OP_GPU_GET_STATUS    : constant Unsigned_32 := 16#0A04#;
   OP_GPU_MAP_FRAMEBUFFER : constant Unsigned_32 := 16#0A05#;
   OP_GPU_PRESENT_BUFFER : constant Unsigned_32 := 16#0A07#;

   GPU_OK              : constant Unsigned_64 := 0;
   GPU_ERR_BAD_STATE   : constant Unsigned_64 := 3;
   GPU_ERR_UNSUPPORTED : constant Unsigned_64 := 5;

   FORMAT_B8G8R8A8_UNORM : constant Unsigned_32 := 1;
   FORMAT_B8G8R8X8_UNORM : constant Unsigned_32 := 2;
   SUBMIT_POLL_LIMIT : constant Natural := 500_000;
   SUBMIT_TIMEOUT_MS : constant Unsigned_64 := 2_000;

   --  Per-command tracing is useful while bringing up the virtqueue, but it is
   --  catastrophic once the display server starts presenting frames. Each frame
   --  issues transfer/flush commands, and debugPrint goes through the kernel
   --  text path. Keep startup/error logging live and leave this off by default.
   TRACE_COMMANDS : constant Boolean := False;


   type VringDesc is record
      addr  : Unsigned_64;
      len   : Unsigned_32;
      flags : Unsigned_16;
      next  : Unsigned_16;
   end record with Size => 128;
   for VringDesc use record
      addr  at 0  range 0 .. 63;
      len   at 8  range 0 .. 31;
      flags at 12 range 0 .. 15;
      next  at 14 range 0 .. 15;
   end record;

   type DescArray is array (0 .. QUEUE_SIZE - 1) of VringDesc;
   type RingArray is array (0 .. QUEUE_SIZE - 1) of Unsigned_16;

   type VringAvail is record
      flags : Unsigned_16;
      idx   : Unsigned_16;
      ring  : RingArray;
   end record with Volatile;
   for VringAvail use record
      flags at 0 range 0 .. 15;
      idx   at 2 range 0 .. 15;
      ring  at 4 range 0 .. QUEUE_SIZE * 16 - 1;
   end record;

   type VringUsedElem is record
      id  : Unsigned_32;
      len : Unsigned_32;
   end record with Size => 64;
   for VringUsedElem use record
      id  at 0 range 0 .. 31;
      len at 4 range 0 .. 31;
   end record;

   type UsedArray is array (0 .. QUEUE_SIZE - 1) of VringUsedElem;
   type VringUsed is record
      flags : Unsigned_16;
      idx   : Unsigned_16;
      ring  : UsedArray;
   end record with Volatile;
   for VringUsed use record
      flags at 0 range 0 .. 15;
      idx   at 2 range 0 .. 15;
      ring  at 4 range 0 .. QUEUE_SIZE * 64 - 1;
   end record;

   descs : DescArray with Import, Address => DMA_BASE + DESC_OFF, Volatile;
   avail : VringAvail with Import, Address => DMA_BASE + AVAIL_OFF, Volatile;
   used  : VringUsed with Import, Address => DMA_BASE + USED_OFF, Volatile;
   cursorDescs : DescArray
     with Import, Address => DMA_BASE + CURSOR_DESC_OFF, Volatile;
   cursorAvail : VringAvail
     with Import, Address => DMA_BASE + CURSOR_AVAIL_OFF, Volatile;
   cursorUsed  : VringUsed
     with Import, Address => DMA_BASE + CURSOR_USED_OFF, Volatile;
   cursorNotifyOffset : Unsigned_64 := 0;
   cursorUsedSeen : Unsigned_16 := 0;
   cursorQueueReady : Boolean := False;

   dmaPhys : Unsigned_64 := 0;
   secondDmaPhys : Unsigned_64 := 0;
   dmaBytes : Unsigned_64 := 0;  --  all DMA banks together
   barPhys : Unsigned_64 := 0;
   commonOff : Unsigned_64 := 0;
   notifyOff : Unsigned_64 := 0;
   isrOff : Unsigned_64 := 0;
   --  devmgr programmed MSI-X entry MSIX_ENTRY for the vector in the
   --  manifest's device slot (docs/msi-interrupts.md); without one the
   --  device signals its legacy line and the ISR register acknowledges it.
   messageInterrupts : Boolean := False;
   interruptBlock : CuBit.Device_Interrupts.Interrupt_Block;
   driverFailed : Boolean := False;
   --  Queues use entry 0; configuration changes entry 1 when devmgr gave
   --  two vectors (the manifest asks for two), else entry 0 too.
   MSIX_ENTRY : constant Unsigned_16 := 0;
   CONFIG_ENTRY : constant Unsigned_16 := 1;
   configEntry : Unsigned_16 := MSIX_ENTRY;
   notifyMult : Unsigned_64 := 0;
   barBytes, notifyBytes : Unsigned_64 := 0;
   queueNotifyOffset : Unsigned_64 := 0;
   gpuPrimary : Boolean := False;
   lastUsedIdx : Unsigned_16 := 0;
   subtype Head_Index is Natural range 0 .. 1;
   selectedHead : Head_Index := 0;
   Test_Startup_Clear_Seen : array (Head_Index) of Boolean := [others => False];
   type Head_Geometry is record
      Width : EDID.Extent := FALLBACK_WIDTH;
      Height : EDID.Extent := FALLBACK_HEIGHT;
   end record;
   geometry : array (Head_Index) of Head_Geometry;
   --  Each head's monitor size from its EDID (zero: unknown), for the
   --  output catalog (display.svc and Desktop compute DPI from it).
   headSize : array (Head_Index) of CuBit.Monitor_EDID.Catalog.Physical_Size;
   --  Each head's monitor as its EDID states it (DISP-016): who it is and
   --  every mode it lists (CuBit.Monitor_EDID.Catalog), each judged against
   --  the scanout buffers (Verdict_Of), for List_Mode and Identify. QEMU
   --  regenerates the EDID when its window changes size (readDisplayEvent).
   type Listed_Modes is access CuBit.Monitor_EDID.Catalog.Mode_List;
   type Head_Monitor is record
      Known : Boolean := False;
      Identity : CuBit.Monitor_EDID.Catalog.Identity;
      Modes : Listed_Modes;
      --  The listed mode last applied by an Exact_Rate Set_Mode (zero:
      --  none); Current_Mode prefers it among modes of the head's size.
      Chosen : Natural := 0;
   end record;
   monitors : array (Head_Index) of Head_Monitor;
   procedure Free is new Ada.Unchecked_Deallocation (CuBit.Monitor_EDID.Catalog.Mode_List, Listed_Modes);
   function Frame_Width (Head : Head_Index) return Unsigned_32 is
     (Unsigned_32 (geometry (Head).Width));
   function Frame_Height (Head : Head_Index) return Unsigned_32 is
     (Unsigned_32 (geometry (Head).Height));
   function Frame_Bytes (Head : Head_Index) return Unsigned_32 is
     (Frame_Width (Head) * Frame_Height (Head) * 4);
   readyHeads : array (Head_Index) of Boolean := [others => False];
   flipsAnnounced : Boolean := False;

   type Command_Phase is
     (Idle, Transfer, Awaiting_Scanout, Set_Scanout, Flush, Awaiting_Vblank, Quarantined);
   subtype Buffer_Index is Natural range 0 .. Scanout_Buffers - 1;
   type Pending_Presentation is record
      Phase : Command_Phase := Idle;
      Buffer : Buffer_Index := 0;
      X, Y, W, H : Natural := 0;
      Clearing : Boolean := False;
      Label : Unsigned_32 := OP_GPU_PRESENT_BUFFER;
      Fence : Unsigned_64 := 0;
      Deadline : Unsigned_64 := 0;
      --  When the Present was accepted (LAT-002, microseconds).
      Armed_Us : Unsigned_64 := 0;
      --  Test mode "vblank": the virtual latch the answer waits for.
      Latch_Us : Unsigned_64 := 0;
   end record;
   Pending : array (Head_Index) of Pending_Presentation;
   --  OP_GPU_MAP_FRAMEBUFFER word 1: a forwardable grant (UI-020).
   GPU_MAP_FORWARDABLE : constant Unsigned_64 := 1;
   --  Each buffer's wrapped CAP_MEMORY objects: forwardable (UI-020) and direct scanout.
   type Lent_Memory is record
      Live : Boolean := False;
      Mem  : CuBit.Handles.Memory_Objects.Memory := CuBit.Handles.Memory_Objects.No_Memory;
   end record;
   Lent    : array (Head_Index, Buffer_Index) of Lent_Memory;
   Scanout : array (Head_Index, Buffer_Index) of Lent_Memory;
   Cursor_Mem : array (Head_Index) of Lent_Memory;
   Fence_Sequence : Unsigned_64 := 0;
   Command_Timeout_Ms : constant Unsigned_64 := 500;
   Command_Stride : constant Storage_Offset := 512;
   function Command_Offset (Head : Head_Index) return Storage_Offset is
     (CMD_OFF + Storage_Offset (Head) * Command_Stride);
   function Response_Offset (Head : Head_Index) return Storage_Offset is
     (RESP_OFF + Storage_Offset (Head) * Command_Stride);
   --  A saved reply (CAP-002): the kernel moves a request's reply into this
   --  process's handle table (a Reply handle, no slot to choose); it is
   --  answered once, later. Keep refuses when one is already held.
   type Owed_Reply is record
      Handle : CuBit.Handles.Reply := CuBit.Handles.No_Reply;
   end record;
   function Keep (Item : in out Owed_Reply) return Boolean is
   begin
      if CuBit.Handles.Valid (Item.Handle) then return False; end if;
      declare
         Saved : constant CuBit.Handles.IPC.Saved_Reply := CuBit.Handles.IPC.Save_Reply;
      begin
         if not Saved.Saved then return False; end if;
         Item.Handle := Saved.Handle;
         return True;
      end;
   end Keep;
   function Answer (Item : in out Owed_Reply; Msg : Message) return Unsigned_64 is
      Delivered : Unsigned_64 := 0;
   begin
      if CuBit.Handles.Valid (Item.Handle) then
         Delivered := replyCap (Item.Handle, Msg);
         Item.Handle := CuBit.Handles.No_Reply;
      end if;
      return Delivered;
   end Answer;
   Head_Replies : array (Head_Index) of Owed_Reply;
   Cursor_Reply, Watch_Reply : Owed_Reply;

   function framebufferOffset
     (index : Natural) return Storage_Offset is
     (Storage_Offset (selectedHead) * bankBytes + FB0_OFF +
        Storage_Offset (index) * bufferCapacity);

   function framebufferPhysical (index : Natural) return Unsigned_64 is
     ((if selectedHead = 0 then dmaPhys else secondDmaPhys) +
        Unsigned_64 (FB0_OFF) + Unsigned_64 (index) * Unsigned_64 (bufferCapacity));

   function resourceId (index : Natural) return Unsigned_32 is
     (Unsigned_32 (1 + selectedHead * Scanout_Buffers + index));

   procedure printDec (val : Unsigned_64) is
      buf : String (1 .. 20);
      pos : Natural := buf'Last;
      v   : Unsigned_64 := val;
   begin
      if v = 0 then
         debugPrint ("0");
         return;
      end if;
      while v > 0 loop
         buf (pos) := Character'Val (Character'Pos ('0') +
                                      Natural (v mod 10));
         v := v / 10;
         pos := pos - 1;
      end loop;
      debugPrint (buf (pos + 1 .. buf'Last));
   end printDec;

   procedure fail (why : String) is
   begin
      debugPrint ("virtio-gpu: " & why & LF);
      driverFailed := True;
   end fail;

   procedure trace (what : String) is
   begin
      if TRACE_COMMANDS then
         debugPrint ("virtio-gpu: " & what & LF);
      end if;
   end trace;

   procedure printHex32 (val : Unsigned_32) is
      hex : constant String := "0123456789ABCDEF";
      outStr : String (1 .. 8);
      v : Unsigned_32 := val;
   begin
      for i in reverse outStr'Range loop
         outStr (i) := hex (Natural (v and 16#F#) + 1);
         v := Shift_Right (v, 4);
      end loop;
      debugPrint (outStr);
   end printHex32;

   function mmioAddr (offset : Unsigned_64) return System.Address is
   begin
      return To_Address (Integer_Address (BAR_VIRT_BASE + commonOff + offset));
   end mmioAddr;

   procedure write8 (offset : Unsigned_64; value : Unsigned_8) is
   begin
      CuBit.Barriers.MMIO_Write8 (mmioAddr (offset), value);
   end write8;

   function read8 (offset : Unsigned_64) return Unsigned_8 is
   begin
      return CuBit.Barriers.MMIO_Read8 (mmioAddr (offset));
   end read8;

   procedure write16 (offset : Unsigned_64; value : Unsigned_16) is
   begin
      CuBit.Barriers.MMIO_Write16 (mmioAddr (offset), value);
   end write16;

   function read16 (offset : Unsigned_64) return Unsigned_16 is
   begin
      return CuBit.Barriers.MMIO_Read16 (mmioAddr (offset));
   end read16;

   procedure write32 (offset : Unsigned_64; value : Unsigned_32) is
   begin
      CuBit.Barriers.MMIO_Write32 (mmioAddr (offset), value);
   end write32;

   function read32 (offset : Unsigned_64) return Unsigned_32 is
   begin
      return CuBit.Barriers.MMIO_Read32 (mmioAddr (offset));
   end read32;

   procedure write64 (offset : Unsigned_64; value : Unsigned_64) is
   begin
      write32 (offset, Unsigned_32 (value and 16#FFFF_FFFF#));
      write32 (offset + 4, Unsigned_32 (Shift_Right (value, 32)));
   end write64;

   procedure notifyQueue is
      notifyAddr : constant System.Address :=
         To_Address (Integer_Address
           (BAR_VIRT_BASE + queueNotifyOffset));
   begin
      CuBit.Barriers.MMIO_Write16 (notifyAddr, CTRL_QUEUE);
   end notifyQueue;

   procedure zeroDma is
      bytes : array (0 .. 16#10_FFFF#) of Unsigned_8
        with Import, Address => DMA_BASE;
   begin
      for i in bytes'Range loop
         bytes (i) := 0;
      end loop;
   end zeroDma;

   procedure put32 (base : Storage_Offset; off : Storage_Offset;
                    value : Unsigned_32) is
      v : Unsigned_32 with Import, Address => DMA_BASE + base + off;
   begin
      v := value;
   end put32;

   procedure put64 (base : Storage_Offset; off : Storage_Offset;
                    value : Unsigned_64) is
      v : Unsigned_64 with Import, Address => DMA_BASE + base + off;
   begin
      v := value;
   end put64;

   function get32 (base : Storage_Offset; off : Storage_Offset)
                   return Unsigned_32 is
      v : Unsigned_32 with Import, Volatile, Address => DMA_BASE + base + off;
   begin
      return v;
   end get32;

   procedure beginCmd (cmd : Unsigned_32) is
   begin
      for i in Storage_Offset range 0 .. 511 loop
         declare
            b : Unsigned_8 with Import, Address => DMA_BASE + CMD_OFF + i;
         begin
            b := 0;
         end;
      end loop;
      for i in Storage_Offset range 0 .. 255 loop
         declare
            b : Unsigned_8 with Import, Address => DMA_BASE + RESP_OFF + i;
         begin
            b := 0;
         end;
      end loop;
      put32 (CMD_OFF, 0, cmd);
   end beginCmd;

   procedure collectCommands;

   function submitCmd (cmdLen : Unsigned_32; respLen : Unsigned_32;
                       expected : Unsigned_32) return Boolean is
      id : constant Natural := BOOT_SYNC_DESC_ID;
      polls : Natural := 0;
      ignoreSleep : Unsigned_64;
      Start_Ms : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Deadline : constant Unsigned_64 :=
        (if Start_Ms /= Unsigned_64'Last and then Start_Ms <= Unsigned_64'Last - SUBMIT_TIMEOUT_MS
         then Start_Ms + SUBMIT_TIMEOUT_MS
         else Unsigned_64'Last);
      typ : Unsigned_32;
   begin
      if TRACE_COMMANDS then
         debugPrint ("virtio-gpu: submit cmd=0x");
         printHex32 (get32 (CMD_OFF, 0));
         debugPrint (" expected=0x");
         printHex32 (expected);
         debugPrint ("" & LF);
      end if;

      bootSyncDone := False;
      bootSyncRespLen := 0;
      descs (id) :=
        (addr  => dmaPhys + Unsigned_64 (CMD_OFF),
         len   => cmdLen,
         flags => VRING_DESC_F_NEXT,
         next  => Unsigned_16 ((id + 1) mod QUEUE_SIZE));
      descs ((id + 1) mod QUEUE_SIZE) :=
        (addr  => dmaPhys + Unsigned_64 (RESP_OFF),
         len   => respLen,
         flags => VRING_DESC_F_WRITE,
         next  => 0);

      avail.ring (Natural (avail.idx mod Unsigned_16 (QUEUE_SIZE))) :=
         Unsigned_16 (id);
      CuBit.Barriers.Write_Barrier;
      avail.idx := avail.idx + 1;
      CuBit.Barriers.Full_Barrier;
      trace ("notify queue");
      notifyQueue;

      while not bootSyncDone loop
         collectCommands;
         exit when bootSyncDone;
         if polls < 5_000 then
            polls := polls + 1;
         else
            declare
               Now_Ms : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
            begin
               if Start_Ms /= Unsigned_64'Last and then Now_Ms /= Unsigned_64'Last then
                  exit when Now_Ms >= Deadline;
               else
                  exit when polls >= SUBMIT_POLL_LIMIT;
                  polls := polls + 1;
               end if;
            end;
            ignoreSleep := CuBit.Waits.Sleep_For (1);
         end if;
      end loop;
      if not bootSyncDone then
         debugPrint ("virtio-gpu: command timeout cmd=0x");
         printHex32 (get32 (CMD_OFF, 0));
         debugPrint (" last_used=");
         printDec (Unsigned_64 (lastUsedIdx));
         debugPrint (" used=");
         printDec (Unsigned_64 (used.idx));
         debugPrint ("" & LF);
         return False;
      end if;

      CuBit.Barriers.Full_Barrier;
      if bootSyncRespLen /= respLen then
         fail ("invalid boot command completion");
         return False;
      end if;
      typ := get32 (RESP_OFF, 0);
      if typ /= expected then
         debugPrint ("virtio-gpu: unexpected response=");
         printDec (Unsigned_64 (typ));
         debugPrint (" expected=");
         printDec (Unsigned_64 (expected));
         debugPrint ("" & LF);
      end if;
      return typ = expected;
   end submitCmd;

   procedure initTransport is
      status : Unsigned_8;
      qsz : Unsigned_16;
      Registers : constant CuBit.Handles.IPC.Description :=
        CuBit.Handles.IPC.Describe (Startup.Registers);
      Notify : constant CuBit.Handles.IPC.Description :=
        CuBit.Handles.IPC.Describe (Startup.Notify);
      Notify_Displacement : Unsigned_64;
      use type CuBit.Handles.ABI.Kind;
      function Fits (Offset, Bytes, Limit : Unsigned_64) return Boolean is
        (Bytes /= 0 and then Offset <= Limit and then Bytes <= Limit - Offset);
   begin
      --  The startup "registers" region devmgr granted: the whole register
      --  BAR, read and write (CAP-002: described by handle, no slot).
      if not Registers.Current or else Registers.Kind /= CuBit.Handles.ABI.Device_Memory
        or else not Registers.Held.Read or else not Registers.Held.Write
        or else Registers.Object /= barPhys or else barPhys mod 4096 /= 0
        or else Registers.Parameter < 4096 or else Registers.Parameter > 1024 * 1024
        or else Registers.Parameter mod 4096 /= 0
        or else barPhys > Unsigned_64'Last - Registers.Parameter
      then fail ("invalid BAR capability"); return; end if;
      barBytes := Registers.Parameter;
      if commonOff mod 4 /= 0 or else notifyOff mod 2 /= 0 or else
        not Fits (commonOff, 56, barBytes) or else
        not Fits (notifyOff, 2, barBytes) or else
        not Fits (isrOff, 1, barBytes) or else
        notifyMult > Unsigned_64 (Unsigned_32'Last)
      then fail ("invalid BAR register spans"); return; end if;
      if not Notify.Current or else Notify.Kind /= CuBit.Handles.ABI.Device_Memory
        or else not Notify.Held.Write
        or else Notify.Object /= barPhys + notifyOff
        or else not Fits (notifyOff, Notify.Parameter, barBytes) or else Notify.Parameter < 2
      then fail ("invalid notify capability"); return; end if;
      notifyBytes := Notify.Parameter;
      trace ("map BAR");
      if not CuBit.Handles.Devices.Map_Device
           (Startup.Registers, barPhys, BAR_VIRT_BASE, barBytes / 4096, Read_Only => False)
      then
         fail ("BAR map failed");
         return;
      end if;
      trace ("BAR mapped");

      trace ("clear DMA");
      zeroDma;
      trace ("DMA clear complete");
      if GPU_Test_Policy.Fail_At_Init then
         fail ("injected init failure (test build init-failure)");
         return;
      end if;

      --  Every MMIO access below is logged before it happens. Primary
      --  virtio-vga bring-up can currently wedge the emulator, so the last
      --  serial line is the breadcrumb that tells us which register access or
      --  transport transition was unsafe.
      if gpuPrimary then
         --  When VirtIO VGA is the primary visible adapter, QEMU's GTK
         --  frontend can wedge if the guest hard-resets the display device
         --  after firmware/GRUB have already used it for scanout. The
         --  headless path tolerates the reset, but the interactive path does
         --  not. Separate virtio-gpu-pci devices still take the normal reset.
         trace ("skip primary device reset");
      else
         trace ("reset device");
         write8 (REG_DEVICE_STATUS, 0);
      end if;

      status := VIRTIO_STATUS_ACKNOWLEDGE;
      trace ("set ACKNOWLEDGE");
      write8 (REG_DEVICE_STATUS, status);
      status := status or VIRTIO_STATUS_DRIVER;
      trace ("set DRIVER");
      write8 (REG_DEVICE_STATUS, status);

      trace ("select feature page 0");
      write32 (REG_DEVICE_FEATURE_SELECT, 0);
      declare
         --  If primary virtio-vga freezes before features0 prints, the
         --  device-feature MMIO read is the next suspect.
         pragma Warnings (Off, "variable * is read but never assigned");
         devFeatures : constant Unsigned_32 := read32 (REG_DEVICE_FEATURE);
         pragma Warnings (On, "variable * is read but never assigned");
         drvFeatures : Unsigned_32 := 0;
         venusMask : constant Unsigned_32 :=
           VV.VIRTIO_GPU_F_VIRGL or VV.VIRTIO_GPU_F_RESOURCE_BLOB or VV.VIRTIO_GPU_F_CONTEXT_INIT;
      begin
         debugPrint ("virtio-gpu: features0=");
         edidSupported := (devFeatures and VV.VIRTIO_GPU_F_EDID) /= 0;
         if edidSupported then
            drvFeatures := drvFeatures or VV.VIRTIO_GPU_F_EDID;
         end if;
         if Startup.Hostmem.Present and then (devFeatures and venusMask) = venusMask then
            venusFeaturesOk := True;
            drvFeatures := drvFeatures or venusMask;
            if (devFeatures and VV.VIRTIO_GPU_F_RESOURCE_UUID) /= 0 then
               drvFeatures := drvFeatures or VV.VIRTIO_GPU_F_RESOURCE_UUID;
            end if;
         end if;
         printDec (Unsigned_64 (devFeatures));
         debugPrint ("" & LF);
         trace ("publish supported feature set");
         write32 (REG_DRIVER_FEATURE_SELECT, 0);
         write32 (REG_DRIVER_FEATURE, drvFeatures);
         if venusFeaturesOk then
            write32 (REG_DEVICE_FEATURE_SELECT, 1);
            declare
               devFeatures1 : constant Unsigned_32 := read32 (REG_DEVICE_FEATURE);
            begin
               write32 (REG_DRIVER_FEATURE_SELECT, 1);
               write32 (REG_DRIVER_FEATURE, devFeatures1 and 1); -- VIRTIO_F_VERSION_1
            end;
         end if;
      end;
      status := status or VIRTIO_STATUS_FEATURES_OK;
      trace ("set FEATURES_OK");
      write8 (REG_DEVICE_STATUS, status);
      if (read8 (REG_DEVICE_STATUS) and VIRTIO_STATUS_FEATURES_OK) = 0 then
         write8 (REG_DEVICE_STATUS, status or VIRTIO_STATUS_FAILED);
         fail ("feature negotiation failed");
         return;
      end if;

      if Startup.Device.Present then
         interruptBlock :=
           CuBit.Device_Interrupts.Block_Of (Startup.Device.Value);
      end if;
      messageInterrupts := interruptBlock.Valid;
      if messageInterrupts then
         configEntry := (if interruptBlock.Count >= 2 then CONFIG_ENTRY else MSIX_ENTRY);
         trace ("route configuration changes to MSI-X");
         write16 (REG_CONFIG_MSIX_VECTOR, configEntry);
         if read16 (REG_CONFIG_MSIX_VECTOR) /= configEntry then
            write8 (REG_DEVICE_STATUS, status or VIRTIO_STATUS_FAILED);
            fail ("configuration MSI-X vector refused");
            return;
         end if;
      end if;

      trace ("select control queue");
      write16 (REG_QUEUE_SELECT, CTRL_QUEUE);
      -- 16-bit queue offset times a validated32-bit multiplier cannot overflow.
      -- Cache only the checked address; later notifications do not trust a
      -- potentially changed device register to choose an MMIO destination.
      Notify_Displacement := Unsigned_64 (read16 (REG_QUEUE_NOTIFY_OFF)) * notifyMult;
      if Notify_Displacement mod 2 /= 0 or else
        not Fits (Notify_Displacement, 2, notifyBytes) then
         fail ("queue notification outside admitted span"); return;
      end if;
      queueNotifyOffset := notifyOff + Notify_Displacement;
      qsz := read16 (REG_QUEUE_SIZE);
      debugPrint ("virtio-gpu: control qsz=");
      printDec (Unsigned_64 (qsz));
      debugPrint ("" & LF);
      if qsz < Unsigned_16 (QUEUE_SIZE) then
         fail ("control queue too small");
         return;
      end if;
      trace ("configure control queue");
      write16 (REG_QUEUE_SIZE, Unsigned_16 (QUEUE_SIZE));
      if messageInterrupts then
         write16 (REG_QUEUE_MSIX_VECTOR, MSIX_ENTRY);
         if read16 (REG_QUEUE_MSIX_VECTOR) /= MSIX_ENTRY then
            write8 (REG_DEVICE_STATUS, status or VIRTIO_STATUS_FAILED);
            fail ("control queue MSI-X vector refused");
            return;
         end if;
      end if;
      write64 (REG_QUEUE_DESC, dmaPhys + Unsigned_64 (DESC_OFF));
      write64 (REG_QUEUE_DRIVER, dmaPhys + Unsigned_64 (AVAIL_OFF));
      write64 (REG_QUEUE_DEVICE, dmaPhys + Unsigned_64 (USED_OFF));
      write16 (REG_QUEUE_ENABLE, 1);

      --  The cursor queue is optional: without it every cursor stays a
      --  software cursor, which display.svc already handles.
      trace ("select cursor queue");
      write16 (REG_QUEUE_SELECT, CURSOR_QUEUE);
      Notify_Displacement := Unsigned_64 (read16 (REG_QUEUE_NOTIFY_OFF)) * notifyMult;
      qsz := read16 (REG_QUEUE_SIZE);
      if Notify_Displacement mod 2 = 0 and then
        Fits (Notify_Displacement, 2, notifyBytes) and then
        qsz >= Unsigned_16 (QUEUE_SIZE)
      then
         write16 (REG_QUEUE_SIZE, Unsigned_16 (QUEUE_SIZE));
         if messageInterrupts then
            write16 (REG_QUEUE_MSIX_VECTOR, MSIX_ENTRY);
         end if;
         write64 (REG_QUEUE_DESC, dmaPhys + Unsigned_64 (CURSOR_DESC_OFF));
         write64 (REG_QUEUE_DRIVER, dmaPhys + Unsigned_64 (CURSOR_AVAIL_OFF));
         write64 (REG_QUEUE_DEVICE, dmaPhys + Unsigned_64 (CURSOR_USED_OFF));
         write16 (REG_QUEUE_ENABLE, 1);
         cursorNotifyOffset := notifyOff + Notify_Displacement;
         cursorQueueReady := True;
      else
         debugPrint ("virtio-gpu: no usable cursor queue; software cursors only" & LF);
      end if;

      status := status or VIRTIO_STATUS_DRIVER_OK;
      trace ("set DRIVER_OK");
      write8 (REG_DEVICE_STATUS, status);
      debugPrint ("virtio-gpu: transport ready queues=");
      printDec (Unsigned_64 (read16 (REG_NUM_QUEUES)));
      debugPrint ("" & LF);
   end initTransport;

   procedure paintFramebuffer (index : Natural) is
      pixels : array (0 .. Natural (Frame_Width (selectedHead) * Frame_Height (selectedHead)) - 1) of Unsigned_32
        with Import, Address => DMA_BASE + framebufferOffset (index);
      color : Unsigned_32;
      x : Natural;
      y : Natural;
   begin
      for i in pixels'Range loop
         x := i mod Natural (Frame_Width (selectedHead));
         y := i / Natural (Frame_Width (selectedHead));
         if x < 8 or else y < 8 or else
            x >= Natural (Frame_Width (selectedHead)) - 8 or else y >= Natural (Frame_Height (selectedHead)) - 8
         then
            color := 16#00FF_FFFF#;
         elsif x < Natural (Frame_Width (selectedHead)) / 3 then
            color := 16#0030_6FE0#;
         elsif x < (Natural (Frame_Width (selectedHead)) * 2) / 3 then
            color := 16#00E0_D040#;
         else
            color := 16#00D040_40#;
         end if;
         pixels (i) := color;
      end loop;
   end paintFramebuffer;

   --  GET_EDID returns the base block and its extensions, up to 1024 bytes.
   EDID_Response_Bytes : constant := 1024;
   EDID_Blocks : constant := EDID_Response_Bytes / CuBit.Monitor_EDID.Catalog.Block_Bytes;
   subtype EDID_Extension_Count is Natural range 0 .. EDID_Blocks - 1;

   --  Read Head's EDID into monitors (Head): identity, physical size and its
   --  listed modes. False (and the monitor unknown) when the host gives none.
   function readEDID (Head : Head_Index; Base : out EDID.Base_Block) return Boolean is
      package C renames CuBit.Monitor_EDID.Catalog;
      type Raw_Blocks is array (0 .. EDID_Blocks - 1) of EDID.Base_Block;
      Raw : Raw_Blocks with Import, Volatile, Address => DMA_BASE + RESP_OFF + 32;
      Size : Unsigned_32;
      Extensions : EDID_Extension_Count;
      M : Head_Monitor renames monitors (Head);
   begin
      Base := [others => 0];
      if not edidSupported then return False; end if;
      beginCmd (CMD_GET_EDID);
      put32 (CMD_OFF, 24, Unsigned_32 (Head));
      if not submitCmd (32, 1056, RESP_OK_EDID) then
         --  A transport timeout is uncertain ownership, not permission to
         --  reuse its command/response storage for another request.
         fail ("GET_EDID transport failure");
         return False;
      end if;
      Size := get32 (RESP_OFF, 24);
      if Size < C.Block_Bytes or else Size > EDID_Response_Bytes or else Size mod C.Block_Bytes /= 0 then
         debugPrint ("virtio-gpu: invalid EDID length; using fallback" & LF);
         return False;
      end if;
      for I in Base'Range loop Base (I) := Raw (0) (I); end loop;
      Extensions := Natural'Min (C.Extensions_Declared (Base), Natural (Size) / C.Block_Bytes - 1);
      declare
         Blocks : C.Block_Array (1 .. Extensions);
      begin
         for B in Blocks'Range loop
            for I in EDID.Base_Block'Range loop Blocks (B) (I) := Raw (B) (I); end loop;
         end loop;
         --  A fresh list each read: a host may add extensions (QEMU adds
         --  a DisplayID block for large windows).
         Free (M.Modes);
         M.Modes := new C.Mode_List (C.Capacity (Extensions));
         C.Collect (Base, Blocks, M.Modes.all);
      end;
      M.Identity := C.Identify (Base);
      M.Known := True;
      M.Chosen := 0;
      headSize (Head) := C.Size_Of (Base);
      debugPrint ("virtio-gpu: EDID head" & Head'Image & " modes" & M.Modes.Count'Image &
        " extensions" & Extensions'Image & LF);
      return True;
   end readEDID;

   procedure selectPreferredMode (Head : Head_Index) is
      Snapshot : EDID.Base_Block;
      Parsed : EDID.Result;
   begin
      if not readEDID (Head, Snapshot) then return; end if;
      Parsed := EDID.Decode (Snapshot);
      if Parsed.Status /= EDID.Accepted then
         debugPrint ("virtio-gpu: EDID " & Parsed.Status'Image & "; using fallback" & LF);
         return;
      end if;
      declare
         Mode : constant EDID.Timing := Parsed.Preferred;
         Bytes : constant Positive := EDID.Buffer_Bytes (Mode.Width, Mode.Height);
      begin
         --  This is a virtual resource-size choice, not physical link training
         --  or a claim that EDID alone authorizes a hardware mode. Keep the
         --  current desktop minimum and the actual owned DMA budget explicit.
         if Mode.Width < MINIMUM_MODE.Width or else Mode.Height < MINIMUM_MODE.Height then
            debugPrint ("virtio-gpu: EDID preference below startup UI minimum; using fallback" & LF);
            return;
         elsif Storage_Offset (Bytes) > bufferCapacity then
            debugPrint ("virtio-gpu: EDID mode exceeds scanout budget; using fallback" & LF);
            return;
         end if;
         geometry (Head) := (Mode.Width, Mode.Height);
         debugPrint ("virtio-gpu: EDID head" & Head'Image &
           " active" & Mode.Width'Image & "x" & Mode.Height'Image &
           " nominal_millihz" & EDID.Refresh_Millihertz (Mode)'Image & LF);
      end;
   end selectPreferredMode;

   --  A virtual output drives any size its buffers hold, from the
   --  desktop's minimum: the monitor's timing details do not matter.
   function Verdict_Of (Mode : EDID.Timing) return OM.Admission is
     (if Mode.Width < MINIMUM_MODE.Width or else Mode.Height < MINIMUM_MODE.Height
      then OM.Below_Minimum_Size
      elsif Storage_Offset (EDID.Buffer_Bytes (Mode.Width, Mode.Height)) > bufferCapacity
      then OM.Above_Scanout_Buffers
      else OM.Admitted);
   function Listed_Refresh (Mode : EDID.Timing) return Unsigned_32 is
     (Unsigned_32 (Unsigned_64'Min (EDID.Refresh_Millihertz (Mode), Unsigned_64 (Unsigned_32'Last))));
   function Sized (Item : CuBit.Monitor_EDID.Catalog.Mode; Width, Height : Unsigned_32) return Boolean is
     (Unsigned_32 (Item.Timing.Width) = Width and then Unsigned_32 (Item.Timing.Height) = Height);

   --  The one listed mode Head runs: the mode last chosen while the head
   --  keeps its size, else the first listed mode of the head's size
   --  (the monitor's preferred one first). Zero when none has its size.
   function Current_Mode (Head : Head_Index) return Natural is
      M : Head_Monitor renames monitors (Head);
      First : Natural := 0;
   begin
      if not M.Known or else M.Modes = null then return 0; end if;
      if M.Chosen in 1 .. M.Modes.Count and then
        Sized (M.Modes.Items (M.Chosen), Frame_Width (Head), Frame_Height (Head))
      then
         return M.Chosen;
      end if;
      for I in 1 .. M.Modes.Count loop
         if Sized (M.Modes.Items (I), Frame_Width (Head), Frame_Height (Head)) then
            if M.Modes.Items (I).Preferred then return I; end if;
            if First = 0 then First := I; end if;
         end if;
      end loop;
      return First;
   end Current_Mode;

   ---------------------------------------------------------------------------
   --  Hardware cursor plane (CuBit.GPU_Plane_Protocol): one plane per head.
   --  display.svc writes the head's mapped backing, Show uploads it with a
   --  fenced TRANSFER_TO_HOST_2D on the control queue and then defines the
   --  cursor on the cursor queue. Moves and hides go straight to the cursor
   --  queue. The host composes the cursor; the guest scanout never holds it.
   ---------------------------------------------------------------------------
   CURSOR_PLANE : constant DPL.Plane_Number := 1;
   CURSOR_PLANES : constant DPL.Plane_Number := 1;
   CURSOR_Z : constant DPL.Plane_Z := 1;
   CURSOR_TRANSFER_ID : constant Natural := 4;
   CURSOR_TRANSFER_CMD : constant Storage_Offset := CMD_OFF + 2 * 512;
   CURSOR_TRANSFER_RESP : constant Storage_Offset := RESP_OFF + 2 * 512;
   UPDATE_CURSOR_BYTES : constant Unsigned_32 := 56;

   --  Above every scanout resource (1 + Head * Scanout_Buffers + index).
   Cursor_Resource_Base : constant := 16#100#;
   function cursorResource (Head : Head_Index) return Unsigned_32 is
     (Unsigned_32 (Cursor_Resource_Base + Head));
   function cursorImageOffset (Head : Head_Index) return Storage_Offset is
     (CURSOR_IMAGE_OFF + Storage_Offset (Head) * CURSOR_IMAGE_BYTES);

   type Cursor_State is record
      Ready : Boolean := False;
      --  Desired host state and whether it still has to be queued.
      Defined : Boolean := False;
      Position : GP.Position;
      Hot_X, Hot_Y : DPL.Hotspot_Coordinate := 0;
      Kind : Unsigned_32 := CMD_UPDATE_CURSOR;
      Dirty : Boolean := False;
   end record;
   cursors : array (Head_Index) of Cursor_State;
   cursorAvailIdx : Unsigned_16 := 0;
   cursorFaulted : Boolean := False;

   type Transfer_Phase is (Idle, Transfer, Quarantined);
   type Cursor_Transfer is record
      Phase : Transfer_Phase := Idle;
      Head : Head_Index := 0;
      Fence : Unsigned_64 := 0;
      Deadline : Unsigned_64 := 0;
      Show : GP.Show;
   end record;
   cursorTransfer : Cursor_Transfer;

   procedure notifyCursorQueue is
   begin
      CuBit.Barriers.MMIO_Write16
        (To_Address (Integer_Address (BAR_VIRT_BASE + cursorNotifyOffset)),
         CURSOR_QUEUE);
   end notifyCursorQueue;

   --  Retire used cursor commands. QEMU completes the cursor queue in order;
   --  anything else is treated as a fault rather than guessed at.
   procedure reclaimCursorQueue is
      Seen : constant Unsigned_16 := cursorUsed.idx;
   begin
      CuBit.Barriers.Read_Barrier;
      if Seen - cursorUsedSeen > cursorAvailIdx - cursorUsedSeen then
         cursorFaulted := True;
         debugPrint ("virtio-gpu: invalid cursor used index" & LF);
         return;
      end if;
      cursorUsedSeen := Seen;
   end reclaimCursorQueue;

   --  Queue the newest state for each head that has a change pending.
   procedure flushCursors is
      Slot : Natural;
      Cmd : Storage_Offset;
   begin
      if not cursorQueueReady or else cursorFaulted then return; end if;
      reclaimCursorQueue;
      for Head in Head_Index loop
         if cursors (Head).Dirty and then
           cursorAvailIdx - cursorUsedSeen < Unsigned_16 (QUEUE_SIZE)
         then
            Slot := Natural (cursorAvailIdx mod Unsigned_16 (QUEUE_SIZE));
            Cmd := CURSOR_CMD_OFF + Storage_Offset (Slot) * CURSOR_CMD_STRIDE;
            for Offset in Storage_Offset range 0 .. CURSOR_CMD_STRIDE - 1 loop
               declare
                  B : Unsigned_8 with Import, Address => DMA_BASE + Cmd + Offset;
               begin
                  B := 0;
               end;
            end loop;
            put32 (Cmd, 0, cursors (Head).Kind);
            put32 (Cmd, 24, Unsigned_32 (Head));
            put32 (Cmd, 28, Unsigned_32'Mod (Integer (cursors (Head).Position.X)));
            put32 (Cmd, 32, Unsigned_32'Mod (Integer (cursors (Head).Position.Y)));
            --  QEMU shows the cursor for MOVE_CURSOR only with a resource.
            put32 (Cmd, 40, (if cursors (Head).Defined then cursorResource (Head) else 0));
            put32 (Cmd, 44, Unsigned_32 (cursors (Head).Hot_X));
            put32 (Cmd, 48, Unsigned_32 (cursors (Head).Hot_Y));
            cursorDescs (Slot) :=
              (dmaPhys + Unsigned_64 (Cmd), UPDATE_CURSOR_BYTES, 0, 0);
            cursorAvail.ring (Slot) := Unsigned_16 (Slot);
            CuBit.Barriers.Full_Barrier;
            cursorAvailIdx := cursorAvailIdx + 1;
            cursorAvail.idx := cursorAvailIdx;
            CuBit.Barriers.Full_Barrier;
            notifyCursorQueue;
            cursors (Head).Dirty := False;
            --  A queued definition is followed only by moves.
            cursors (Head).Kind := CMD_MOVE_CURSOR;
         end if;
      end loop;
   end flushCursors;

   function cursorsPending return Boolean is
     (for some C of cursors => C.Dirty);

   --  Boot only: one 64x64 ARGB resource per ready head.
   procedure createCursor (Head : Head_Index) is
   begin
      if not cursorQueueReady then return; end if;
      beginCmd (CMD_RESOURCE_CREATE_2D);
      put32 (CMD_OFF, 24, cursorResource (Head));
      put32 (CMD_OFF, 28, FORMAT_B8G8R8A8_UNORM);
      put32 (CMD_OFF, 32, CURSOR_EXTENT);
      put32 (CMD_OFF, 36, CURSOR_EXTENT);
      if not submitCmd (40, 24, RESP_OK_NODATA) then
         debugPrint ("virtio-gpu: cursor resource rejected; software cursors only" & LF);
         return;
      end if;
      beginCmd (CMD_RESOURCE_ATTACH);
      put32 (CMD_OFF, 24, cursorResource (Head));
      put32 (CMD_OFF, 28, 1);
      put64 (CMD_OFF, 32, dmaPhys + Unsigned_64 (cursorImageOffset (Head)));
      put32 (CMD_OFF, 40, CURSOR_IMAGE_BYTES);
      put32 (CMD_OFF, 44, 0);
      if not submitCmd (48, 24, RESP_OK_NODATA) then
         debugPrint ("virtio-gpu: cursor backing rejected; software cursors only" & LF);
         return;
      end if;
      cursors (Head).Ready := True;
      debugPrint ("virtio-gpu: hardware cursor plane head" & Head'Image & LF);
   end createCursor;

   --  Two complete 2D resources of the selected head's geometry on its
   --  fixed buffers, the first one scanned out. display.svc updates the
   --  inactive backing and asks for the switch only after the transfer has
   --  completed, so the host never scans a resource while it is changing.
   --  Synchronous: only with no other command outstanding (boot, or a mode
   --  change on an idle device). False after a transport failure (fail).
   function bringUpScanout return Boolean is
      ok : Boolean;
   begin
      for index in Buffer_Index loop
         trace ("cmd RESOURCE_CREATE_2D");
         beginCmd (CMD_RESOURCE_CREATE_2D);
         put32 (CMD_OFF, 24, resourceId (index));
         put32 (CMD_OFF, 28, FORMAT_B8G8R8X8_UNORM);
         put32 (CMD_OFF, 32, Frame_Width (selectedHead));
         put32 (CMD_OFF, 36, Frame_Height (selectedHead));
         ok := submitCmd (40, 24, RESP_OK_NODATA);
         if not ok then
            fail ("RESOURCE_CREATE_2D failed");
            return False;
         end if;

         trace ("cmd RESOURCE_ATTACH_BACKING");
         beginCmd (CMD_RESOURCE_ATTACH);
         put32 (CMD_OFF, 24, resourceId (index));
         put32 (CMD_OFF, 28, 1);
         put64
           (CMD_OFF, 32,
            framebufferPhysical (index));
         put32 (CMD_OFF, 40, Frame_Bytes (selectedHead));
         put32 (CMD_OFF, 44, 0);
         ok := submitCmd (48, 24, RESP_OK_NODATA);
         if not ok then
            fail ("RESOURCE_ATTACH_BACKING failed");
            return False;
         end if;

         trace ("cmd TRANSFER_TO_HOST_2D");
         beginCmd (CMD_TRANSFER_TO_HOST_2D);
         put32 (CMD_OFF, 24, 0);
         put32 (CMD_OFF, 28, 0);
         put32 (CMD_OFF, 32, Frame_Width (selectedHead));
         put32 (CMD_OFF, 36, Frame_Height (selectedHead));
         put64 (CMD_OFF, 40, 0);
         put32 (CMD_OFF, 48, resourceId (index));
         put32 (CMD_OFF, 52, 0);
         GM.Add (uploads, Unsigned_64 (Frame_Bytes (selectedHead)));
         ok := submitCmd (56, 24, RESP_OK_NODATA);
         if not ok then
            fail ("TRANSFER_TO_HOST_2D failed");
            return False;
         end if;
      end loop;

      trace ("cmd SET_SCANOUT");
      beginCmd (CMD_SET_SCANOUT);
      put32 (CMD_OFF, 24, 0);
      put32 (CMD_OFF, 28, 0);
      put32 (CMD_OFF, 32, Frame_Width (selectedHead));
      put32 (CMD_OFF, 36, Frame_Height (selectedHead));
      put32 (CMD_OFF, 40, Unsigned_32 (selectedHead));
      put32 (CMD_OFF, 44, resourceId (0));
      ok := submitCmd (48, 24, RESP_OK_NODATA);
      if not ok then
         fail ("SET_SCANOUT failed");
         return False;
      end if;

      trace ("cmd RESOURCE_FLUSH");
      beginCmd (CMD_RESOURCE_FLUSH);
      put32 (CMD_OFF, 24, 0);
      put32 (CMD_OFF, 28, 0);
      put32 (CMD_OFF, 32, Frame_Width (selectedHead));
      put32 (CMD_OFF, 36, Frame_Height (selectedHead));
      put32 (CMD_OFF, 40, resourceId (0));
      put32 (CMD_OFF, 44, 0);
      ok := submitCmd (48, 24, RESP_OK_NODATA);
      if not ok then
         fail ("RESOURCE_FLUSH failed");
         return False;
      end if;
      return True;
   end bringUpScanout;

   --  "WxH" with no padding (log markers the tests match).
   function Dimensions (Width, Height : Natural) return String is
      W : constant String := Width'Image;
      H : constant String := Height'Image;
   begin
      return W (W'First + 1 .. W'Last) & "x" & H (H'First + 1 .. H'Last);
   end Dimensions;

   --  The catalog entry of Head reports the head's geometry as current.
   procedure noteCurrentMode (Head : Head_Index) is
   begin
      for Index in 1 .. scanouts.Count loop
         if scanouts.Items (Index).Native_Number = OD.Native_Output_Number (Head) then
            declare
               Detected : constant OD.Description := scanouts.Items (Index);
            begin
               scanouts.Items (Index) :=
                 (OD.Backend_Ready, OD.Virtio_GPU,
                  OD.Native_Output_Number (Head),
                  Detected.Advertised_Width, Detected.Advertised_Height,
                  OD.Millimetres (headSize (Head).Width_MM), OD.Millimetres (headSize (Head).Height_MM),
                  OD.Lit, OD.Unknown_Connector,
                  OD.Extent (Frame_Width (Head)), OD.Extent (Frame_Height (Head)));
            end;
         end if;
      end loop;
   end noteCurrentMode;

   procedure initGpu is
      ok : Boolean;
      function Decimal (Value : Unsigned_32) return String is
         Text : constant String := Value'Image;
      begin
         return Text (Text'First + 1 .. Text'Last);
      end Decimal;
   begin
      trace ("cmd GET_DISPLAY_INFO");
      beginCmd (CMD_GET_DISPLAY_INFO);
      ok := submitCmd (24, 408, RESP_OK_DISPLAY_INFO);
      if not ok then
         fail ("GET_DISPLAY_INFO failed");
         return;
      end if;

      for Index in Scanout_Number loop
         declare
            Offset : constant Storage_Offset :=
              DISPLAY_HEADER_BYTES + Storage_Offset (Index) * DISPLAY_ENTRY_BYTES;
            Width : constant Unsigned_32 := get32 (RESP_OFF, Offset + 8);
            Height : constant Unsigned_32 := get32 (RESP_OFF, Offset + 12);
            Enabled : constant Unsigned_32 := get32 (RESP_OFF, Offset + 16);
         begin
            if Index = 0 or else Enabled /= 0 then
               debugPrint ("virtio-gpu: scanout" & Decimal (Unsigned_32 (Index)) &
                 " " & Decimal (Width) & "x" & Decimal (Height) &
                 " enabled=" & Decimal (Enabled) & LF);
            end if;
            if Enabled /= 0 then
               if Width not in 1 .. Unsigned_32 (OD.Extent'Last) or else
                  Height not in 1 .. Unsigned_32 (OD.Extent'Last)
               then
                  fail ("invalid scanout dimensions");
                  return;
               end if;
               scanouts.Count := scanouts.Count + 1;
               scanouts.Items (scanouts.Count) :=
                 (OD.Detected_Only, OD.Virtio_GPU,
                  OD.Native_Output_Number (Index),
                  OD.Extent (Width), OD.Extent (Height), 0, 0, OD.Lit, OD.Unknown_Connector);
            end if;
         end;
      end loop;

      for Head in Head_Index loop
         selectedHead := Head;
         -- GET_DISPLAY_INFO advertises the host's preferred viewport, not a
         -- required resource size. In particular GTK can replace the command
         -- line hint with its initial 640x480 widget size. Prefer validated
         -- EDID geometry within owned storage; otherwise retain 1024x768.
         -- Never size DMA allocations or copy spans from unchecked hints.
         if Head = 0 or else (secondDmaPhys /= 0 and then
           (for some Index in 1 .. scanouts.Count =>
              scanouts.Items (Index).Native_Number = Head))
         then
            selectPreferredMode (Head);
            if driverFailed then
               return;
            end if;
            trace ("paint test framebuffer");
            paintFramebuffer (0);
            paintFramebuffer (1);
            trace ("test framebuffer painted");
            if not bringUpScanout then
               return;
            end if;

            debugPrint ("virtio-gpu: scanout test frame presented" & LF);
            noteCurrentMode (Head);
            createCursor (Head);
            readyHeads (Head) := True;
         end if;
      end loop;
      selectedHead := 0;
   end initGpu;


   procedure clearFb (bufferIndex : Natural; color : Unsigned_32) is
      pixels : array (0 .. Natural (Frame_Width (selectedHead) * Frame_Height (selectedHead)) - 1) of Unsigned_32
        with Import, Address => DMA_BASE + framebufferOffset (bufferIndex);
   begin
      for i in pixels'Range loop
         pixels (i) := color;
      end loop;
   end clearFb;

   ---------------------------------------------------------------------------
   --  Mode changes (CuBit.Output_Modes). A host changes its preferred mode
   --  (QEMU: the window was resized, VIRTIO_GPU_EVENT_DISPLAY). The driver
   --  re-reads GET_DISPLAY_INFO, publishes the preference in its catalog
   --  (Advertised) under a new revision and answers the watcher. display.svc
   --  decides when to switch: Set_Mode on an idle device, fitted to the
   --  fixed scanout buffers (OM.Fit).
   ---------------------------------------------------------------------------
   VIRTIO_GPU_EVENT_DISPLAY : constant Unsigned_32 := 1;
   ISR_CONFIG_CHANGE : constant Unsigned_8 := 2;
   --  struct virtio_gpu_config: events_read, events_clear, num_scanouts.
   GPU_CONFIG_EVENTS_READ  : constant Unsigned_64 := 0;
   GPU_CONFIG_EVENTS_CLEAR : constant Unsigned_64 := 4;
   GPU_CONFIG_BYTES : constant := 16;
   CMD_RESOURCE_UNREF : constant Unsigned_32 := 16#0102#;
   deviceOff : Unsigned_64 := 0;
   deviceConfigReady : Boolean := False;
   modeRevision : OM.Revision := 1;
   watchArmed : Boolean := False;
   displayEventPending : Boolean := False;

   --  The device configuration structure, at its own offset in the BAR
   --  (read32/write32 address the common configuration).
   function configWord (Offset : Unsigned_64) return Unsigned_32 is
   begin
      return CuBit.Barriers.MMIO_Read32
        (To_Address (Integer_Address (BAR_VIRT_BASE + deviceOff + Offset)));
   end configWord;
   procedure setConfigWord (Offset : Unsigned_64; Value : Unsigned_32) is
   begin
      CuBit.Barriers.MMIO_Write32
        (To_Address (Integer_Address (BAR_VIRT_BASE + deviceOff + Offset)),
         Value);
   end setConfigWord;

   --  Synchronous commands need the control queue to themselves.
   function commandsIdle return Boolean is
     ((for all P of Pending => P.Phase = Idle) and then
      cursorTransfer.Phase = Idle);

   watchWaker : CuBit.Handles.Notifications.Waker := CuBit.Handles.Notifications.No_Waker;

   procedure answerWatch is
      Ignored : Unsigned_64;
   begin
      if watchArmed then
         watchArmed := False;
         Ignored := Answer (Watch_Reply, CuBit.Desktop_Messages.From_Wire
           (OM.Encode_Watch (OD.GPU_Backend, modeRevision)));
      end if;
      if CuBit.Handles.Notifications.Valid (watchWaker) then
         Ignored := CuBit.Handles.Notifications.Wake (watchWaker);
      end if;
   end answerWatch;

   procedure bumpRevision is
   begin
      if modeRevision < OM.Revision'Last then
         modeRevision := modeRevision + 1;
      end if;
      answerWatch;
   end bumpRevision;

   --  VIRTIO_GPU_EVENT_DISPLAY: acknowledge it, re-read the host's preferred
   --  modes and publish those that changed.
   procedure readDisplayEvent is
      Events : Unsigned_32;
      Changed : Boolean := False;
      Reread : array (Head_Index) of Boolean := [others => False];
   begin
      displayEventPending := False;
      if not deviceConfigReady then return; end if;
      Events := configWord (GPU_CONFIG_EVENTS_READ);
      if (Events and VIRTIO_GPU_EVENT_DISPLAY) = 0 then
         debugPrint ("virtio-gpu: configuration change without display event" & LF);
         return;
      end if;
      setConfigWord (GPU_CONFIG_EVENTS_CLEAR, VIRTIO_GPU_EVENT_DISPLAY);
      beginCmd (CMD_GET_DISPLAY_INFO);
      if not submitCmd (24, 408, RESP_OK_DISPLAY_INFO) then
         fail ("GET_DISPLAY_INFO failed");
         return;
      end if;
      for Index in 1 .. scanouts.Count loop
         declare
            Item : OD.Description renames scanouts.Items (Index);
            Offset : constant Storage_Offset := DISPLAY_HEADER_BYTES +
              Storage_Offset (Item.Native_Number) * DISPLAY_ENTRY_BYTES;
            Width : constant Unsigned_32 := get32 (RESP_OFF, Offset + 8);
            Height : constant Unsigned_32 := get32 (RESP_OFF, Offset + 12);
            Enabled : constant Unsigned_32 := get32 (RESP_OFF, Offset + 16);
         begin
            --  A disabled or degenerate preference (a closed or minimized
            --  window) changes nothing: the output keeps its mode.
            if Enabled /= 0 and then
              Width in 1 .. Unsigned_32 (OD.Extent'Last) and then
              Height in 1 .. Unsigned_32 (OD.Extent'Last) and then
              (OD.Extent (Width) /= Item.Advertised_Width or else
               OD.Extent (Height) /= Item.Advertised_Height)
            then
               Item.Advertised_Width := OD.Extent (Width);
               Item.Advertised_Height := OD.Extent (Height);
               Changed := True;
               if Item.Native_Number <= Head_Index'Last then
                  Reread (Head_Index (Item.Native_Number)) := True;
               end if;
               debugPrint ("virtio-gpu: display change head" & Item.Native_Number'Image &
                 " preferred " & Dimensions (Natural (Width), Natural (Height)) & LF);
            end if;
         end;
      end loop;
      --  QEMU's EDID follows the window: re-read the mode lists (after the
      --  loop: GET_EDID reuses the response buffer the loop reads).
      for Head in Head_Index loop
         if Reread (Head) then
            declare
               Ignored_Base : EDID.Base_Block;
            begin
               if not readEDID (Head, Ignored_Base) then
                  monitors (Head).Known := False;
                  if driverFailed then
                     return;
                  end if;
               end if;
            end;
         end if;
      end loop;
      if Changed then
         bumpRevision;
      end if;
   end readDisplayEvent;

   --  Switch Head to Wanted, fitted to its scanout buffers. Old resources go
   --  (UNREF also ends their scanout); new ones are built on the same fixed
   --  buffers, cleared to black. Only on an idle device (commandsIdle).
   --  The listed, admitted mode of Head an Exact_Rate request names; zero
   --  when none.
   function Named_Mode (Head : Head_Index; Wanted : OM.Mode_Request) return Natural is
      M : Head_Monitor renames monitors (Head);
   begin
      if Wanted.Rate /= OM.Exact_Rate or else not M.Known or else M.Modes = null then
         return 0;
      end if;
      for I in 1 .. M.Modes.Count loop
         if Sized (M.Modes.Items (I), Unsigned_32 (Wanted.Size.Width), Unsigned_32 (Wanted.Size.Height))
           and then Listed_Refresh (M.Modes.Items (I).Timing) = Wanted.Refresh
           and then Verdict_Of (M.Modes.Items (I).Timing) = OM.Admitted
         then
            return I;
         end if;
      end loop;
      return 0;
   end Named_Mode;

   --  Switch Head to Wanted: a Best_Rate size fitted to the scanout buffers
   --  (OM.Fit; a host window), an Exact_Rate one only when it names an
   --  admitted listed mode, at its size.
   procedure applyMode (Head : Head_Index; Wanted : OM.Mode_Request; Result : out OM.Mode_Result) is
      Named : constant Natural := Named_Mode (Head, Wanted);
      Fitted : constant OM.Mode :=
        (if Wanted.Rate = OM.Exact_Rate then Wanted.Size
         else OM.Fit (Wanted.Size, MINIMUM_MODE, OM.Byte_Count (bufferCapacity)));
      Black : constant Unsigned_32 := 0;
   begin
      Result := (OM.DP.Bad_State,
                 (OD.Extent (Frame_Width (Head)), OD.Extent (Frame_Height (Head))));
      if Wanted.Rate = OM.Exact_Rate and then Named = 0 then
         Result.Status := OM.DP.Invalid_Request;
         return;
      end if;
      if not readyHeads (Head) or else not commandsIdle then
         return;
      end if;
      monitors (Head).Chosen := Named;
      if Fitted = Result.Current then
         Result.Status := OM.DP.Success;
         return;
      end if;
      selectedHead := Head;
      for index in Buffer_Index loop
         beginCmd (CMD_RESOURCE_UNREF);
         put32 (CMD_OFF, 24, resourceId (index));
         if not submitCmd (32, 24, RESP_OK_NODATA) then
            fail ("RESOURCE_UNREF failed");
            readyHeads (Head) := False;
            return;
         end if;
      end loop;
      geometry (Head) := (EDID.Extent (Fitted.Width), EDID.Extent (Fitted.Height));
      clearFb (0, Black);
      clearFb (1, Black);
      if not bringUpScanout then
         readyHeads (Head) := False;
         return;
      end if;
      noteCurrentMode (Head);
      debugPrint ("virtio-gpu: head" & Head'Image & " mode" &
        " " & Dimensions (Fitted.Width, Fitted.Height) & LF);
      Result := (OM.DP.Success, Fitted);
      bumpRevision;
   end applyMode;

   --  A presented frame's answer carries its host fence timing (LAT-002):
   --  armed when the Present was accepted, latched when the flush fence was
   --  seen complete. No refresh exists, so no period.
   function presentTiming (Item : Pending_Presentation; Success : Boolean)
     return CuBit.Present_Timing.Reply_Words is
      Seen : constant Unsigned_64 := CuBit.Monotonic.Microseconds;
   begin
      if not Success or else Item.Clearing or else Item.Label /= OP_GPU_PRESENT_BUFFER or else
        Seen = CuBit.Monotonic.Unavailable_Us or else Item.Armed_Us = CuBit.Monotonic.Unavailable_Us or else
        Item.Armed_Us > Seen
      then
         return [0, 0, 0];
      end if;
      pragma Warnings (Off, "condition is always *");
      if GPU_Test_Policy.Vblank_Period_Us /= 0 and then Item.Latch_Us /= 0 and then
        Item.Latch_Us >= Item.Armed_Us and then Item.Latch_Us <= Seen and then
        Seen - Item.Latch_Us <= CuBit.Present_Timing.Maximum_Lag_Us
      then
         return CuBit.Present_Timing.Encode_Reply
           ((CuBit.Present_Timing.Hardware_Latch, Item.Armed_Us, Item.Latch_Us, Seen,
             GPU_Test_Policy.Vblank_Period_Us));
      end if;
      pragma Warnings (On, "condition is always *");
      return CuBit.Present_Timing.Encode_Reply
        ((CuBit.Present_Timing.Host_Fence, Item.Armed_Us, Seen, Seen, 0));
   end presentTiming;

   --  Test mode "vblank": the first grid point after Now.
   pragma Warnings (Off, "condition is always *");
   function Next_Vblank (Now : Unsigned_64) return Unsigned_64 is
     (if GPU_Test_Policy.Vblank_Period_Us = 0 then Now
      else (Now / GPU_Test_Policy.Vblank_Period_Us + 1) * GPU_Test_Policy.Vblank_Period_Us);
   pragma Warnings (On, "condition is always *");

   procedure finishPresentation (Head : Head_Index; Success : Boolean) is
      Item : Pending_Presentation renames Pending (Head);
      Timing : constant CuBit.Present_Timing.Reply_Words := presentTiming (Item, Success);
      Timed : constant Boolean := Timing (1) /= 0 or else Timing (2) /= 0 or else Timing (3) /= 0;
      Response : constant Message :=
        (tag => (label => Item.Label, length => (if Timed then 4 else 1),
                 protocol => 0, ipc => <>, reserved => 0), authorityTag => 0,
         words => [(if Success then GPU_OK else GPU_ERR_BAD_STATE), Timing (1), Timing (2), Timing (3)], senderDomain => <>);
      Ignored : Unsigned_64;
   begin
      if Success then
         if not flipsAnnounced and then not Item.Clearing then
            debugPrint ("virtio-gpu: page flipping active" & LF);
            flipsAnnounced := True;
         end if;
      end if;
      if Item.Phase in Transfer | Awaiting_Scanout | Set_Scanout | Flush | Awaiting_Vblank then
         Ignored := Answer (Head_Replies (Head), Response);
      end if;
      Item.Phase := (if Success then Idle else Quarantined);
      --  Failure is permanent until a separately designed adapter reset.
      --  In particular a timeout does NOT return DMA ownership or authorize
      --  rewriting the descriptor, response buffer or scanout backing.
   end finishPresentation;

   procedure issueCommand (Head : Head_Index) is
      Item : Pending_Presentation renames Pending (Head);
      Cmd : constant Storage_Offset := Command_Offset (Head);
      Resp : constant Storage_Offset := Response_Offset (Head);
      ID : constant Natural := Head * 2;
      Resource : constant Unsigned_32 := Unsigned_32 (1 + Head * Scanout_Buffers + Item.Buffer);
      Length : Unsigned_32 := 48;
      Now : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
   begin
      if Fence_Sequence = Unsigned_64'Last or else
        Now > Unsigned_64'Last - Command_Timeout_Ms
      then
         finishPresentation (Head, False);
         return;
      end if;
      for Offset in Storage_Offset range 0 .. Command_Stride - 1 loop
         declare
            C : Unsigned_8 with Import, Address => DMA_BASE + Cmd + Offset;
            R : Unsigned_8 with Import, Address => DMA_BASE + Resp + Offset;
         begin
            C := 0;
            R := 0;
         end;
      end loop;
      Fence_Sequence := Fence_Sequence + 1;
      Item.Fence := Fence_Sequence;
      Item.Deadline := Now + Command_Timeout_Ms;
      --  Fence completion is the backend boundary, not a photon timestamp.
      put32 (Cmd, 4, 1); -- VIRTIO_GPU_FLAG_FENCE
      put64 (Cmd, 8, Item.Fence);
      case Item.Phase is
         when Transfer | Flush =>
            put32 (Cmd, 0, (if Item.Phase = Transfer then
                            CMD_TRANSFER_TO_HOST_2D else CMD_RESOURCE_FLUSH));
            put32 (Cmd, 24, Unsigned_32 (Item.X));
            put32 (Cmd, 28, Unsigned_32 (Item.Y));
            put32 (Cmd, 32, Unsigned_32 (Item.W));
            put32 (Cmd, 36, Unsigned_32 (Item.H));
            if Item.Phase = Transfer then
               put64 (Cmd, 40, Unsigned_64 ((Item.Y * Natural (Frame_Width (Head)) + Item.X) * 4));
               put32 (Cmd, 48, Resource);
               Length := 56;
               GM.Add (uploads, Unsigned_64 (Item.W) * Unsigned_64 (Item.H) * 4);
            else
               put32 (Cmd, 40, Resource);
            end if;
         when Set_Scanout =>
            put32 (Cmd, 0, CMD_SET_SCANOUT);
            put32 (Cmd, 32, Frame_Width (Head));
            put32 (Cmd, 36, Frame_Height (Head));
            put32 (Cmd, 40, Unsigned_32 (Head));
            put32 (Cmd, 44, Resource);
         when Idle | Awaiting_Scanout | Awaiting_Vblank | Quarantined =>
            return;
      end case;
      descs (ID) :=
        (dmaPhys + Unsigned_64 (Cmd), Length, VRING_DESC_F_NEXT, Unsigned_16 (ID + 1));
      descs (ID + 1) :=
        (dmaPhys + Unsigned_64 (Resp), 24, VRING_DESC_F_WRITE, 0);
      avail.ring (Natural (avail.idx mod Unsigned_16 (QUEUE_SIZE))) := Unsigned_16 (ID);
      --  Publish all command/pixel/descriptor writes before
      --  the producer index, and the index before notifying the device.
      CuBit.Barriers.Full_Barrier;
      avail.idx := avail.idx + 1;
      CuBit.Barriers.Full_Barrier;
      notifyQueue;
   end issueCommand;

   procedure finishCursorTransfer (Success : Boolean) is
      Ignored : Unsigned_64;
      Head : constant Head_Index := cursorTransfer.Head;
   begin
      if cursorTransfer.Phase /= Transfer then return; end if;
      if Success then
         cursors (Head).Defined := True;
         cursors (Head).Kind := CMD_UPDATE_CURSOR;
         cursors (Head).Position := cursorTransfer.Show.At_Position;
         cursors (Head).Hot_X := cursorTransfer.Show.Hot_X;
         cursors (Head).Hot_Y := cursorTransfer.Show.Hot_Y;
         cursors (Head).Dirty := True;
         flushCursors;
         cursorTransfer.Phase := Idle;
      else
         --  Like presentation failures: the backing stays owned by the
         --  device until a designed reset; no further cursor uploads.
         cursorTransfer.Phase := Quarantined;
         debugPrint ("virtio-gpu: cursor upload failed" & LF);
      end if;
      Ignored := Answer (Cursor_Reply, CuBit.Desktop_Messages.From_Wire
        (GP.Encode_Status (GP.Show_Plane,
           (if Success then GP.Accepted else GP.Bad_State))));
   end finishCursorTransfer;

   procedure issueCursorTransfer is
      Now : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Head : constant Head_Index := cursorTransfer.Head;
   begin
      if Fence_Sequence = Unsigned_64'Last or else
        Now > Unsigned_64'Last - Command_Timeout_Ms
      then
         finishCursorTransfer (False);
         return;
      end if;
      for Offset in Storage_Offset range 0 .. Command_Stride - 1 loop
         declare
            C : Unsigned_8 with Import, Address => DMA_BASE + CURSOR_TRANSFER_CMD + Offset;
            R : Unsigned_8 with Import, Address => DMA_BASE + CURSOR_TRANSFER_RESP + Offset;
         begin
            C := 0;
            R := 0;
         end;
      end loop;
      Fence_Sequence := Fence_Sequence + 1;
      cursorTransfer.Fence := Fence_Sequence;
      cursorTransfer.Deadline := Now + Command_Timeout_Ms;
      put32 (CURSOR_TRANSFER_CMD, 0, CMD_TRANSFER_TO_HOST_2D);
      put32 (CURSOR_TRANSFER_CMD, 4, 1); -- VIRTIO_GPU_FLAG_FENCE
      put64 (CURSOR_TRANSFER_CMD, 8, cursorTransfer.Fence);
      put32 (CURSOR_TRANSFER_CMD, 32, CURSOR_EXTENT);
      put32 (CURSOR_TRANSFER_CMD, 36, CURSOR_EXTENT);
      put32 (CURSOR_TRANSFER_CMD, 48, cursorResource (Head));
      descs (CURSOR_TRANSFER_ID) :=
        (dmaPhys + Unsigned_64 (CURSOR_TRANSFER_CMD), 56, VRING_DESC_F_NEXT,
         Unsigned_16 (CURSOR_TRANSFER_ID + 1));
      descs (CURSOR_TRANSFER_ID + 1) :=
        (dmaPhys + Unsigned_64 (CURSOR_TRANSFER_RESP), 24, VRING_DESC_F_WRITE, 0);
      avail.ring (Natural (avail.idx mod Unsigned_16 (QUEUE_SIZE))) :=
        Unsigned_16 (CURSOR_TRANSFER_ID);
      CuBit.Barriers.Full_Barrier;
      avail.idx := avail.idx + 1;
      CuBit.Barriers.Full_Barrier;
      notifyQueue;
   end issueCursorTransfer;

   procedure collectCommands (Progress : out Boolean) is
      Entry_Value : VringUsedElem;
      Head : Head_Index;
      Resp : Storage_Offset;
      Fence : Unsigned_64;
      Now : Unsigned_64;
   begin
      Progress := False;
      if used.idx - lastUsedIdx > Unsigned_16 (QUEUE_SIZE) then
         Progress := True;
         for H in Head_Index loop finishPresentation (H, False); end loop;
         lastUsedIdx := used.idx;
         debugPrint ("virtio-gpu: invalid used ring distance" & LF);
         return;
      end if;
      --  Bounded even if the peer produces completions continuously.
      for Count in 1 .. QUEUE_SIZE loop
         exit when used.idx = lastUsedIdx;
         Progress := True;
         CuBit.Barriers.Read_Barrier;
         Entry_Value := used.ring (Natural (lastUsedIdx mod Unsigned_16 (QUEUE_SIZE)));
         lastUsedIdx := lastUsedIdx + 1;
         if Entry_Value.id = Unsigned_32 (CURSOR_TRANSFER_ID) then
            declare
               Fence_Seen : constant Unsigned_64 :=
                 Unsigned_64 (get32 (CURSOR_TRANSFER_RESP, 8)) or
                 Shift_Left (Unsigned_64 (get32 (CURSOR_TRANSFER_RESP, 12)), 32);
            begin
               finishCursorTransfer
                 (Entry_Value.len = 24 and then
                  get32 (CURSOR_TRANSFER_RESP, 0) = RESP_OK_NODATA and then
                  get32 (CURSOR_TRANSFER_RESP, 4) = 1 and then
                  Fence_Seen = cursorTransfer.Fence);
            end;
            goto Next_Completion;
         elsif Entry_Value.id = Unsigned_32 (VENUS_SYNC_DESC_ID) then
            venusSyncRespLen := Entry_Value.len;
            venusSyncBusy := False;
            venusSyncDone := True;
            goto Next_Completion;
         elsif Entry_Value.id = Unsigned_32 (BOOT_SYNC_DESC_ID) then
            bootSyncRespLen := Entry_Value.len;
            bootSyncDone := True;
            goto Next_Completion;
         elsif Entry_Value.id in 8 | 10 | 12 then
            declare
               Slot : constant Natural := Natural ((Entry_Value.id - 8) / 2);
            begin
               if venusAsync (Slot).Busy then
                  if venusAsync (Slot).Session in VV.Session_Slot
                    and then venusAsync (Slot).Ring_Idx in VV.Timeline_Idx
                  then
                     declare
                        Sess : constant VV.Session_Slot := venusAsync (Slot).Session;
                        Ring : constant VV.Timeline_Idx := venusAsync (Slot).Ring_Idx;
                     begin
                        if venusAsync (Slot).Fence > venusState.Sessions (Sess).Completed (Ring) then
                           venusState.Sessions (Sess).Completed (Ring) := venusAsync (Slot).Fence;
                        end if;
                     end;
                  end if;
                  venusAsync (Slot).Busy := False;
               end if;
            end;
            goto Next_Completion;
         elsif Entry_Value.id /= 0 and then Entry_Value.id /= 2 then
            for H in Head_Index loop finishPresentation (H, False); end loop;
            debugPrint ("virtio-gpu: invalid used descriptor" & LF);
            return;
         end if;
         Head := Natural (Entry_Value.id / 2);
         if Pending (Head).Phase /= Quarantined then
            Resp := Response_Offset (Head);
            Fence := Unsigned_64 (get32 (Resp, 8)) or
              Shift_Left (Unsigned_64 (get32 (Resp, 12)), 32);
            if Pending (Head).Phase in Idle | Awaiting_Scanout | Awaiting_Vblank or else Entry_Value.len /= 24 or else
              get32 (Resp, 0) /= RESP_OK_NODATA or else
              get32 (Resp, 4) /= 1 or else Fence /= Pending (Head).Fence
            then
               finishPresentation (Head, False);
               debugPrint ("virtio-gpu: invalid fenced completion" & LF);
            else
               case Pending (Head).Phase is
                  when Transfer =>
                     pragma Warnings (Off, "condition is always *");
                     if Head = 0 and then not Pending (Head).Clearing and then
                       GPU_Test_Policy.Delay_First_Output_Ms /= 0
                     then
                        Pending (Head).Phase := Awaiting_Scanout;
                        Pending (Head).Deadline := CuBit.Monotonic.Milliseconds +
                          GPU_Test_Policy.Delay_First_Output_Ms;
                     else
                        Pending (Head).Phase :=
                          (if Pending (Head).Clearing and Pending (Head).Buffer > 0
                           then Flush else Set_Scanout);
                        issueCommand (Head);
                     end if;
                     pragma Warnings (On, "condition is always *");
                  when Set_Scanout =>
                     Pending (Head).Phase := Flush;
                     issueCommand (Head);
                  when Flush =>
                     pragma Warnings (Off, "condition is always *");
                     if Pending (Head).Clearing and Pending (Head).Buffer > 0 then
                        Pending (Head).Buffer := Pending (Head).Buffer - 1;
                        Pending (Head).Phase := Transfer;
                        issueCommand (Head);
                     elsif GPU_Test_Policy.Vblank_Period_Us /= 0 and then not Pending (Head).Clearing then
                        --  Test mode "vblank": answer at the next virtual latch.
                        Pending (Head).Phase := Awaiting_Vblank;
                        Pending (Head).Latch_Us := Next_Vblank (CuBit.Monotonic.Microseconds);
                     else
                        finishPresentation (Head, True);
                     end if;
                     pragma Warnings (On, "condition is always *");
                  when Idle | Awaiting_Scanout | Awaiting_Vblank | Quarantined => null;
               end case;
            end if;
         end if;
         <<Next_Completion>>
      end loop;
      Now := CuBit.Monotonic.Milliseconds;
      if cursorTransfer.Phase = Transfer and then Now >= cursorTransfer.Deadline then
         Progress := True;
         finishCursorTransfer (False);
         debugPrint ("virtio-gpu: cursor upload timeout" & LF);
      end if;
      if cursorsPending then
         declare
            Avail_Before : constant Unsigned_16 := cursorAvailIdx;
         begin
            flushCursors;
            if cursorAvailIdx /= Avail_Before then
               Progress := True;
            end if;
         end;
      end if;
      for H in Head_Index loop
         if Pending (H).Phase = Awaiting_Vblank and then
           CuBit.Monotonic.Microseconds >= Pending (H).Latch_Us
         then
            Progress := True;
            finishPresentation (H, True);
         elsif Pending (H).Phase = Awaiting_Scanout and then Now >= Pending (H).Deadline then
            Progress := True;
            Pending (H).Phase := Set_Scanout;
            issueCommand (H);
         elsif Pending (H).Phase in Transfer | Set_Scanout | Flush and then
           Now >= Pending (H).Deadline
         then
            Progress := True;
            finishPresentation (H, False);
            debugPrint ("virtio-gpu: asynchronous command timeout" & LF);
         end if;
      end loop;
   end collectCommands;

   procedure collectCommands is
      Ignored_Progress : Boolean;
   begin
      collectCommands (Ignored_Progress);
   end collectCommands;

   ---------------------------------------------------------------------------
   --  VirtIO-GPU Venus 3D / blob transport & render-session service
   ---------------------------------------------------------------------------
   function Venus_Addr (Off : Storage_Offset) return System.Address is
     (To_Address (Integer_Address (venusDmaVirt) + Integer_Address (Off)));

   procedure vput8 (Off : Storage_Offset; Val : Unsigned_8) is
      V : Unsigned_8 with Import, Address => Venus_Addr (Off);
   begin
      V := Val;
   end vput8;

   procedure vput32 (Off : Storage_Offset; Val : Unsigned_32) is
      V : Unsigned_32 with Import, Address => Venus_Addr (Off);
   begin
      V := Val;
   end vput32;

   procedure vput64 (Off : Storage_Offset; Val : Unsigned_64) is
      V : Unsigned_64 with Import, Address => Venus_Addr (Off);
   begin
      V := Val;
   end vput64;

   function vget8 (Off : Storage_Offset) return Unsigned_8 is
      V : Unsigned_8 with Import, Volatile, Address => Venus_Addr (Off);
   begin
      return V;
   end vget8;

   function vget32 (Off : Storage_Offset) return Unsigned_32 is
      V : Unsigned_32 with Import, Volatile, Address => Venus_Addr (Off);
   begin
      return V;
   end vget32;

   procedure vzero (Off : Storage_Offset; Bytes : Storage_Offset) is
   begin
      for I in 0 .. Bytes - 1 loop
         vput8 (Off + I, 0);
      end loop;
   end vzero;

   function Venus_Submit_Sync
     (Cmd_Len  : Unsigned_32;
      Resp_Len : Unsigned_32;
      Expected : Unsigned_32) return Boolean
   is
      Start_Ms : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Deadline : constant Unsigned_64 :=
        (if Start_Ms /= Unsigned_64'Last and then Start_Ms <= Unsigned_64'Last - 5_000
         then Start_Ms + 5_000 else Unsigned_64'Last);
      Polls : Natural := 0;
      Ignore_Sleep : Unsigned_64;
   begin
      if venusSyncBusy then
         return False;
      end if;
      vzero (VENUS_SYNC_RESP_OFF, Storage_Offset (Unsigned_32'Min (Resp_Len, 4_096)));
      venusSyncBusy := True;
      venusSyncDone := False;
      venusSyncRespLen := 0;
      descs (VENUS_SYNC_DESC_ID) :=
        (addr  => venusDmaPhys + Unsigned_64 (VENUS_SYNC_CMD_OFF),
         len   => Cmd_Len,
         flags => VRING_DESC_F_NEXT,
         next  => Unsigned_16 (VENUS_SYNC_DESC_ID + 1));
      descs (VENUS_SYNC_DESC_ID + 1) :=
        (addr  => venusDmaPhys + Unsigned_64 (VENUS_SYNC_RESP_OFF),
         len   => Resp_Len,
         flags => VRING_DESC_F_WRITE,
         next  => 0);
      avail.ring (Natural (avail.idx mod Unsigned_16 (QUEUE_SIZE))) :=
        Unsigned_16 (VENUS_SYNC_DESC_ID);
      CuBit.Barriers.Full_Barrier;
      avail.idx := avail.idx + 1;
      CuBit.Barriers.Full_Barrier;
      notifyQueue;

      while not venusSyncDone loop
         collectCommands;
         exit when venusSyncDone;
         if Polls < 2_000 then
            Polls := Polls + 1;
         else
            declare
               Now : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
            begin
               exit when Now /= Unsigned_64'Last and then Now >= Deadline;
            end;
            Ignore_Sleep := CuBit.Waits.Sleep_For (1);
         end if;
      end loop;
      if not venusSyncDone then
         debugPrint ("virtio-gpu: Venus sync cmd timeout cmd=0x");
         printHex32 (vget32 (VENUS_SYNC_CMD_OFF));
         debugPrint ("" & LF);
         return False;
      end if;
      CuBit.Barriers.Read_Barrier;
      declare
         Resp_Type : constant Unsigned_32 := vget32 (VENUS_SYNC_RESP_OFF);
      begin
         if venusSyncRespLen < 24 or else Resp_Type /= Expected then
            debugPrint ("virtio-gpu: Venus cmd=0x");
            printHex32 (vget32 (VENUS_SYNC_CMD_OFF));
            debugPrint (" resp=0x");
            printHex32 (Resp_Type);
            debugPrint (" expected=0x");
            printHex32 (Expected);
            debugPrint ("" & LF);
            return False;
         end if;
         return True;
      end;
   end Venus_Submit_Sync;

   procedure Venus_Destroy_Resource_At (Slot : VV.Resource_Slot) is
      R : VV.Resource_Record renames venusState.Resources (Slot);
      Ignore : Boolean;
   begin
      if not R.In_Use then
         return;
      end if;
      if R.Hostmem_Mapped then
         vzero (VENUS_SYNC_CMD_OFF, 32);
         vput32 (VENUS_SYNC_CMD_OFF, VV.CMD_RESOURCE_UNMAP_BLOB);
         vput32 (VENUS_SYNC_CMD_OFF + 16, R.Ctx_Id);
         vput32 (VENUS_SYNC_CMD_OFF + 24, R.Res_Id);
         Ignore := Venus_Submit_Sync (32, 24, VV.RESP_OK_NODATA);
         VV.Free_Hostmem (venusState, R.Hostmem_Page, R.Hostmem_Pages);
      end if;
      if R.Ctx_Id /= 0 then
         vzero (VENUS_SYNC_CMD_OFF, 32);
         vput32 (VENUS_SYNC_CMD_OFF, VV.CMD_CTX_DETACH_RESOURCE);
         vput32 (VENUS_SYNC_CMD_OFF + 16, R.Ctx_Id);
         vput32 (VENUS_SYNC_CMD_OFF + 24, R.Res_Id);
         Ignore := Venus_Submit_Sync (32, 24, VV.RESP_OK_NODATA);
      end if;
      vzero (VENUS_SYNC_CMD_OFF, 32);
      vput32 (VENUS_SYNC_CMD_OFF, VV.CMD_RESOURCE_UNREF);
      vput32 (VENUS_SYNC_CMD_OFF + 24, R.Res_Id);
      Ignore := Venus_Submit_Sync (32, 24, VV.RESP_OK_NODATA);
      if R.Owner_Session in VV.Session_Slot
        and then venusState.Sessions (R.Owner_Session).Charged_Bytes >= R.Aligned_Bytes
      then
         venusState.Sessions (R.Owner_Session).Charged_Bytes :=
           venusState.Sessions (R.Owner_Session).Charged_Bytes - R.Aligned_Bytes;
      end if;
      R := (others => <>);
   end Venus_Destroy_Resource_At;

   procedure Venus_Cleanup_Session (Sess : VV.Session_Slot) is
      package MO renames CuBit.Handles.Memory_Objects;
      package MA renames Memory_Object_ABI;
      Ignore_B : Boolean;
      Ignore_O : MA.Outcome;
      pragma Unreferenced (Ignore_B, Ignore_O);
   begin
      VV.Release_Exclusive_If_Owner (venusState, Sess);
      --  Wait briefly for any in-flight async GPU fences belonging to this session.
      declare
         Start_Ms : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
         Busy : Boolean;
         Ignore_S : Unsigned_64;
      begin
         loop
            collectCommands;
            Busy := False;
            for K in venusAsync'Range loop
               if venusAsync (K).Busy and then venusAsync (K).Session = Sess then
                  Busy := True;
                  exit;
               end if;
            end loop;
            exit when not Busy;
            exit when CuBit.Monotonic.Milliseconds - Start_Ms >= 500;
            Ignore_S := CuBit.Waits.Sleep_For (1);
         end loop;
      end;
      for R in VV.Resource_Slot loop
         if venusState.Resources (R).In_Use
           and then venusState.Resources (R).Owner_Session = Sess
         then
            Venus_Destroy_Resource_At (R);
         end if;
      end loop;
      if venusState.Sessions (Sess).Ctx_Created then
         vzero (VENUS_SYNC_CMD_OFF, 24);
         vput32 (VENUS_SYNC_CMD_OFF, VV.CMD_CTX_DESTROY);
         vput32 (VENUS_SYNC_CMD_OFF + 16, venusState.Sessions (Sess).Ctx_Id);
         Ignore_B := Venus_Submit_Sync (24, 24, VV.RESP_OK_NODATA);
         venusState.Sessions (Sess).Ctx_Created := False;
         venusState.Sessions (Sess).Ctx_Id := 0;
      end if;
      if MO.Valid (venusSubmitMem (Sess)) then
         Ignore_O := MO.Revoke (venusSubmitMem (Sess));
         Ignore_B := MO.Close (venusSubmitMem (Sess));
         venusSubmitMem (Sess) := MO.No_Memory;
      end if;
   end Venus_Cleanup_Session;

   procedure Arm_Venus_Render_Control is
      package HIPC renames CuBit.Handles.IPC;
      package N renames CuBit.Handles.Notifications;
      use type N.ABI.Outcome;
      Waker : N.Waker := N.No_Waker;
      Watch_Msg : Message := NULL_MESSAGE;
      Watch_Res : HIPC.Call_Result;
      Ignore_Close : Boolean;
      pragma Unreferenced (Ignore_Close);
   begin
      if venusRenderCtrlArmed or else not Startup.Render_Control.Present then
         return;
      end if;
      if N.Mint_Thread_Waker (Badge => 4, Grant => False, Result => Waker) = N.ABI.Ok then
         Watch_Msg.tag := (label => VV.Watch_Control_Label, length => 0,
                           protocol => 0, ipc => <>, reserved => 0);
         Watch_Res := HIPC.Call_With
           (Startup.Render_Control.Value, Watch_Msg,
            CuBit.Monotonic.Milliseconds + 1_000,
            [1 => HIPC.Moved (Waker)], 0);
         if not Watch_Res.Sent_Taken then
            Ignore_Close := N.Close (Waker);
         elsif Watch_Res.Tag.label = CuBit.Kernel_ABI.REPLY_OK then
            venusRenderCtrlArmed := True;
            debugPrint ("virtio-gpu: Venus render control armed with devmgr" & LF);
         else
            debugPrint ("virtio-gpu: Venus render control watch rejected" & LF);
         end if;
      end if;
   end Arm_Venus_Render_Control;

   procedure Service_Venus_Render_Control (Progress : out Boolean) is
      package HIPC renames CuBit.Handles.IPC;
      Pull_Msg : Message := NULL_MESSAGE;
      Ans_Msg  : Message := NULL_MESSAGE;
      Tag      : MessageTag;
      Resp_W   : VV.Words;
      Aborted  : Natural := 0;
   begin
      Progress := False;
      if not venusRenderCtrlArmed or else not Startup.Render_Control.Present then
         return;
      end if;
      for Turn in 1 .. 4 loop
         Pull_Msg := NULL_MESSAGE;
         Pull_Msg.tag := (label => VV.Take_Control_Label, length => 0,
                          protocol => 0, ipc => <>, reserved => 0);
         Tag := HIPC.Call (Startup.Render_Control.Value, Pull_Msg,
                           CuBit.Monotonic.Milliseconds + 5);
         exit when Tag.label /= VV.Op_Render_Control or else Tag.length /= 4;
         Progress := True;

         VV.Handle_Control
           (venusState,
            [Pull_Msg.words (0), Pull_Msg.words (1), Pull_Msg.words (2), Pull_Msg.words (3)],
            Resp_W, Aborted);
         if Aborted in VV.Session_Slot then
            Venus_Cleanup_Session (Aborted);
         end if;

         Ans_Msg := NULL_MESSAGE;
         Ans_Msg.tag := (label => VV.Answer_Control_Label, length => 4,
                         protocol => Tag.protocol, ipc => <>, reserved => 0);
         Ans_Msg.words := [Resp_W (0), Resp_W (1), Resp_W (2), Resp_W (3)];
         Tag := HIPC.Call (Startup.Render_Control.Value, Ans_Msg,
                           CuBit.Monotonic.Milliseconds + 50);
      end loop;
   end Service_Venus_Render_Control;

   procedure initVenus is
      package HIPC renames CuBit.Handles.IPC;
      use type CuBit.Handles.ABI.Kind;
      Hostmem_Desc : CuBit.Handles.IPC.Description;
      Dma_Msg : Message := NULL_MESSAGE;
      Dma_Tag : MessageTag;
      Num_Capsets : Unsigned_32 := 0;
      Found_Venus : Boolean := False;
      Max_Ver, Max_Size : Unsigned_32 := 0;
   begin
      if not Startup.Hostmem.Present or else not Startup.Render_Control.Present then
         return;
      end if;
      Hostmem_Desc := HIPC.Describe (Startup.Hostmem.Value);
      if not Hostmem_Desc.Current
        or else Hostmem_Desc.Kind /= CuBit.Handles.ABI.Device_Memory
        or else not Hostmem_Desc.Held.Read or else not Hostmem_Desc.Held.Write
        or else not Hostmem_Desc.Held.Grant
        or else Hostmem_Desc.Parameter < 4096
      then
         debugPrint ("virtio-gpu: invalid hostmem capability; Venus disabled" & LF);
         Arm_Venus_Render_Control;
         return;
      end if;
      VV.Init (venusState, Hostmem_Desc.Object, Hostmem_Desc.Parameter);

      if not venusFeaturesOk or else not deviceConfigReady then
         debugPrint ("virtio-gpu: Venus features unavailable" & LF);
         Arm_Venus_Render_Control;
         return;
      end if;

      --  Wait for devmgr to finish Phase 3 boot and enter its main IPC loop.
      declare
         Dma_OK : Boolean := False;
         Ignore_S : Unsigned_64;
      begin
         for Attempt in 1 .. 200 loop
            exit when CuBit.Foundation.Runtime.Stop_Requested;
            Dma_Msg := NULL_MESSAGE;
            Dma_Msg.tag := (label => VV.Devmgr_Venus_DMA_Query_Label, length => 0,
                            protocol => 0, ipc => <>, reserved => 0);
            Dma_Tag := HIPC.Call (Startup.Render_Control.Value, Dma_Msg,
                                  CuBit.Monotonic.Milliseconds + 500);
            if Dma_Tag.label = CuBit.Kernel_ABI.REPLY_OK and then Dma_Tag.length = 4
              and then Dma_Msg.words (0) /= 0 and then Dma_Msg.words (1) >= 2 * 1024 * 1024
              and then Dma_Msg.words (2) /= 0
            then
               Dma_OK := True;
               exit;
            end if;
            Ignore_S := CuBit.Waits.Sleep_For (10);
         end loop;
         if not Dma_OK then
            debugPrint ("virtio-gpu: Venus DMA query failed" & LF);
            Arm_Venus_Render_Control;
            return;
         end if;
      end;
      venusDmaPhys := Dma_Msg.words (0);
      venusDmaVirt := Dma_Msg.words (2);

      Num_Capsets := CuBit.Barriers.MMIO_Read32
        (To_Address (Integer_Address (BAR_VIRT_BASE + deviceOff + 12)));
      debugPrint ("virtio-gpu: num_capsets=");
      printDec (Unsigned_64 (Num_Capsets));
      debugPrint ("" & LF);

      for Idx in 0 .. Natural (Unsigned_32'Min (Num_Capsets, 16)) loop
         exit when Unsigned_32 (Idx) >= Num_Capsets;
         vzero (VENUS_SYNC_CMD_OFF, 32);
         vput32 (VENUS_SYNC_CMD_OFF, VV.CMD_GET_CAPSET_INFO);
         vput32 (VENUS_SYNC_CMD_OFF + 24, Unsigned_32 (Idx));
         if Venus_Submit_Sync (32, 40, VV.RESP_OK_CAPSET_INFO) then
            declare
               Cid : constant Unsigned_32 := vget32 (VENUS_SYNC_RESP_OFF + 24);
               Ver : constant Unsigned_32 := vget32 (VENUS_SYNC_RESP_OFF + 28);
               Sz  : constant Unsigned_32 := vget32 (VENUS_SYNC_RESP_OFF + 32);
            begin
               if Cid = VV.CAPSET_VENUS and then Sz > 0 and then Sz <= VV.Max_Capset_Bytes then
                  Found_Venus := True;
                  Max_Ver := Ver;
                  Max_Size := Sz;
                  exit;
               end if;
            end;
         end if;
      end loop;

      if not Found_Venus then
         debugPrint ("virtio-gpu: Venus capset not offered by host" & LF);
         Arm_Venus_Render_Control;
         return;
      end if;

      vzero (VENUS_SYNC_CMD_OFF, 32);
      vput32 (VENUS_SYNC_CMD_OFF, VV.CMD_GET_CAPSET);
      vput32 (VENUS_SYNC_CMD_OFF + 24, VV.CAPSET_VENUS);
      vput32 (VENUS_SYNC_CMD_OFF + 28, Max_Ver);
      if not Venus_Submit_Sync (32, 24 + Max_Size, VV.RESP_OK_CAPSET) then
         debugPrint ("virtio-gpu: GET_CAPSET(Venus) failed" & LF);
         Arm_Venus_Render_Control;
         return;
      end if;

      venusState.Capset_Max_Version := Max_Ver;
      venusState.Capset_Size := Max_Size;
      for I in 0 .. Natural (Max_Size) - 1 loop
         venusState.Capset_Data (I) := vget8 (VENUS_SYNC_RESP_OFF + 24 + Storage_Offset (I));
      end loop;
      venusState.Ready := True;
      venusEnabled := True;
      debugPrint ("virtio-gpu: Venus ready ver=");
      printDec (Unsigned_64 (Max_Ver));
      debugPrint (" capset_bytes=");
      printDec (Unsigned_64 (Max_Size));
      debugPrint (" hostmem_pages=");
      printDec (Unsigned_64 (venusState.Hostmem_Page_Limit));
      debugPrint ("" & LF);
      Arm_Venus_Render_Control;
   end initVenus;

   procedure Reply_4W (From : Process_ID; Label : Unsigned_32; W : VV.Words) is
      Msg : Message := NULL_MESSAGE;
      Ignore : Unsigned_64;
   begin
      if W (0) /= 0 and then W (0) /= VV.Status_Busy then
         debugPrint ("virtio-gpu: Venus op=0x");
         printHex32 (Label);
         debugPrint (" err=");
         printDec (W (0));
         debugPrint ("" & LF);
      end if;
      Msg.tag := (label => Label, length => 4, protocol => 0, ipc => <>, reserved => 0);
      Msg.words := [W (0), W (1), W (2), W (3)];
      Ignore := reply (From, Msg);
   end Reply_4W;

   procedure Handle_Venus_Request (From : Process_ID; Req : Message) is
      package H renames CuBit.Handles;
      package HIPC renames CuBit.Handles.IPC;
      package MO renames CuBit.Handles.Memory_Objects;
      package MA renames Memory_Object_ABI;
      use type MA.Outcome;
      use type HIPC.Reply_Outcome;
      Label : constant Unsigned_32 := Req.tag.label;
      Tag   : constant Unsigned_64 := Req.authorityTag;
   begin
      if Label = VV.Op_Device_Query then
         Reply_4W (From, Label, VV.Handle_Device_Query
           (venusState, Tag, [Req.words (0), Req.words (1), Req.words (2), Req.words (3)]));
         return;
      end if;

      if Label = VV.Op_Close_Own_Session then
         declare
            Sess : constant Natural := VV.Find_Any_Session (venusState, Tag);
         begin
            if Sess = 0 then
               Reply_4W (From, Label, [VV.Status_Denied, 1, 0, 0]);
            else
               Venus_Cleanup_Session (Sess);
               venusState.Sessions (Sess).Phase := VV.Slot_Retired;
               venusState.Sessions (Sess).Charged_Bytes := 0;
               Reply_4W (From, Label, [VV.Status_OK, 1, Tag, 0]);
            end if;
         end;
         return;
      end if;

      if Label = VV.Op_Poll_Retirement then
         declare
            Sess : constant Natural := VV.Find_Any_Session (venusState, Tag);
         begin
            if Sess = 0 then
               Reply_4W (From, Label, [VV.Status_Denied, 1, 0, 0]);
            elsif venusState.Sessions (Sess).Phase = VV.Slot_Retired then
               Reply_4W (From, Label, [VV.Status_OK, 1, 0, 0]);
            else
               Reply_4W (From, Label, [VV.Status_Bad_State, 1, 0, 0]);
            end if;
         end;
         return;
      end if;

      if Label = VV.Op_Session_Status then
         declare
            Sess : constant Natural := VV.Find_Active_Session (venusState, Tag);
         begin
            if Sess = 0 then
               Reply_4W (From, Label, [VV.Status_Denied, 1, 0, 0]);
            else
               Reply_4W (From, Label, [VV.Status_OK, 1, 0, 0]);
            end if;
         end;
         return;
      end if;

      if Label = VV.Op_Memory_Budget or else Label = VV.Op_Session_Accounting then
         declare
            Sess : constant Natural := VV.Find_Active_Session (venusState, Tag);
            Limit_B : constant Unsigned_64 :=
              Unsigned_64 (venusState.Hostmem_Page_Limit) * VV.Page_Bytes;
         begin
            if Sess = 0 then
               Reply_4W (From, Label, [VV.Status_Denied, 1, 0, 0]);
            elsif Label = VV.Op_Memory_Budget then
               Reply_4W (From, Label,
                 [VV.Status_OK, 1, Limit_B,
                  Unsigned_64 (venusState.Hostmem_Used_Pages) * VV.Page_Bytes]);
            else
               Reply_4W (From, Label,
                 [VV.Status_OK, 1, Limit_B, venusState.Sessions (Sess).Charged_Bytes]);
            end if;
         end;
         return;
      end if;

      if Label = VV.Op_Exclusive_Lease then
         declare
            Sess   : constant Natural := VV.Find_Active_Session (venusState, Tag);
            Subop  : constant Unsigned_64 := Req.words (0);
         begin
            if Sess = 0 or else not venusEnabled then
               Reply_4W (From, Label, [VV.Status_Denied, 0, 0, 0]);
               return;
            end if;
            if Subop = VV.Lease_Subop_Query then
               declare
                  Owner_Code : constant Unsigned_64 :=
                    (if venusState.Exclusive_Owner = 0 then 0
                     elsif venusState.Exclusive_Owner = Sess then 1
                     else 2);
               begin
                  Reply_4W (From, Label,
                    [VV.Status_OK, Unsigned_64 (venusState.Exclusive_Token),
                     Owner_Code, Unsigned_64 (VV.Other_Active_Sessions (venusState, Sess))]);
               end;
            elsif Subop = VV.Lease_Subop_Acquire then
               if venusState.Exclusive_Owner /= 0 and then venusState.Exclusive_Owner /= Sess then
                  Reply_4W (From, Label, [VV.Status_Busy, 0, 0, 0]);
                  return;
               end if;
               --  Drain all in-flight async GPU work from other sessions before
               --  granting exclusive shielded ownership.
               declare
                  Start_Ms : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
                  Foreign_Busy : Boolean := False;
                  Quiesced : Unsigned_64 := 0;
                  Ignore_S : Unsigned_64;
                  pragma Unreferenced (Ignore_S);
                  Token    : VV.Exclusive_Lease_Token;
               begin
                  for K in venusAsync'Range loop
                     if venusAsync (K).Busy and then venusAsync (K).Session /= Sess then
                        Quiesced := Quiesced + 1;
                     end if;
                  end loop;
                  loop
                     collectCommands;
                     Foreign_Busy := False;
                     for K in venusAsync'Range loop
                        if venusAsync (K).Busy and then venusAsync (K).Session /= Sess then
                           Foreign_Busy := True;
                           exit;
                        end if;
                     end loop;
                     exit when not Foreign_Busy;
                     exit when CuBit.Monotonic.Milliseconds - Start_Ms >= 2_000;
                     Ignore_S := CuBit.Waits.Sleep_For (1);
                  end loop;
                  if Foreign_Busy then
                     Reply_4W (From, Label, [VV.Status_Busy, 0, 0, 0]);
                     return;
                  end if;
                  VV.Grant_Exclusive_Lease (venusState, Sess, Token);
                  Reply_4W (From, Label,
                    [VV.Status_OK, Unsigned_64 (Token), Quiesced,
                     Unsigned_64 (VV.Other_Active_Sessions (venusState, Sess))]);
               end;
            elsif Subop = VV.Lease_Subop_Release then
               if venusState.Exclusive_Owner /= Sess then
                  Reply_4W (From, Label, [VV.Status_Bad_State, 0, 0, 0]);
               else
                  VV.Release_Exclusive_If_Owner (venusState, Sess);
                  Reply_4W (From, Label, [VV.Status_OK, 0, 0, 0]);
               end if;
            else
               Reply_4W (From, Label, [VV.Status_Bad_Request, 0, 0, 0]);
            end if;
         end;
         return;
      end if;

      --  All Venus transport opcodes require an active render session and ready Venus.
      declare
         Sess : constant Natural := VV.Find_Active_Session (venusState, Tag);
      begin
         if Sess = 0 or else not venusEnabled then
            Reply_4W (From, Label, [VV.Status_Denied, 1, 0, 0]);
            return;
         end if;

         case Label is
            when VV.Op_Venus_Get_Capset =>
               if Req.words (0) /= 1 then
                  Reply_4W (From, Label, [VV.Status_Bad_Request, 1, 0, 0]);
                  return;
               end if;
               if Req.words (1) = 16#FFFF# then
                  Reply_4W (From, Label,
                    [VV.Status_OK, Unsigned_64 (venusState.Capset_Size),
                     Unsigned_64 (venusState.Capset_Max_Version),
                     Unsigned_64 (VV.Max_Timelines)]);
                  return;
               end if;
               declare
                  Chunk : constant Unsigned_64 := Req.words (1);
                  Base  : constant Natural := Natural (Unsigned_64'Min (Chunk, 32) * 24);
                  W1, W2, W3 : Unsigned_64 := 0;
                  function Read_U64 (At_Off : Natural) return Unsigned_64 is
                     Acc : Unsigned_64 := 0;
                  begin
                     for B in 0 .. 7 loop
                        if At_Off + B < Natural (venusState.Capset_Size) then
                           Acc := Acc or Shift_Left
                             (Unsigned_64 (venusState.Capset_Data (At_Off + B)), B * 8);
                        end if;
                     end loop;
                     return Acc;
                  end Read_U64;
               begin
                  if Base >= VV.Max_Capset_Bytes then
                     Reply_4W (From, Label, [VV.Status_Bad_Request, 1, 0, 0]);
                     return;
                  end if;
                  W1 := Read_U64 (Base);
                  W2 := Read_U64 (Base + 8);
                  W3 := Read_U64 (Base + 16);
                  Reply_4W (From, Label, [VV.Status_OK, W1, W2, W3]);
               end;

            when VV.Op_Venus_Ctx_Init =>
               if Req.words (0) /= 1 then
                  Reply_4W (From, Label, [VV.Status_Bad_Request, 1, 0, 0]);
                  return;
               end if;
               if not venusState.Sessions (Sess).Ctx_Created then
                  declare
                     Capset_Id : constant Unsigned_32 :=
                       Unsigned_32 (Req.words (1) and 16#FF#);
                     New_Ctx : constant Unsigned_32 := venusState.Next_Ctx_Id;
                  begin
                     venusState.Next_Ctx_Id := venusState.Next_Ctx_Id + 1;
                     vzero (VENUS_SYNC_CMD_OFF, 96);
                     vput32 (VENUS_SYNC_CMD_OFF, VV.CMD_CTX_CREATE);
                     vput32 (VENUS_SYNC_CMD_OFF + 16, New_Ctx);
                     vput32 (VENUS_SYNC_CMD_OFF + 24, 5); -- nlen = "venus"
                     vput32 (VENUS_SYNC_CMD_OFF + 28, Capset_Id); -- context_init
                     vput8 (VENUS_SYNC_CMD_OFF + 32, Character'Pos ('v'));
                     vput8 (VENUS_SYNC_CMD_OFF + 33, Character'Pos ('e'));
                     vput8 (VENUS_SYNC_CMD_OFF + 34, Character'Pos ('n'));
                     vput8 (VENUS_SYNC_CMD_OFF + 35, Character'Pos ('u'));
                     vput8 (VENUS_SYNC_CMD_OFF + 36, Character'Pos ('s'));
                     if not Venus_Submit_Sync (96, 24, VV.RESP_OK_NODATA) then
                        Reply_4W (From, Label, [VV.Status_Unavailable, 1, 0, 0]);
                        return;
                     end if;
                     venusState.Sessions (Sess).Ctx_Id := New_Ctx;
                     venusState.Sessions (Sess).Ctx_Created := True;
                  end;
               end if;
               Reply_4W (From, Label,
                 [VV.Status_OK, Unsigned_64 (venusState.Sessions (Sess).Ctx_Id),
                  Unsigned_64 (VV.Max_Timelines), 0]);

            when VV.Op_Venus_Open_Submit_Buf =>
               declare
                  Buf_Off : constant Storage_Offset :=
                    VENUS_SUBMIT_BUF_BASE + Storage_Offset (Sess - 1) * Storage_Offset (VV.Submit_Buf_Bytes);
                  Pages : constant MA.Page_Count := MA.Page_Count (VV.Submit_Buf_Bytes / VV.Page_Bytes);
                  Msg : Message := NULL_MESSAGE;
                  Res : HIPC.Reply_Result;
               begin
                  if not MO.Valid (venusSubmitMem (Sess)) then
                     vzero (Buf_Off, Storage_Offset (VV.Submit_Buf_Bytes));
                     if MO.Wrap_Owned
                          (MO.Own_Process, Venus_Addr (Buf_Off), Pages,
                           Writable => True, Item => venusSubmitMem (Sess), Grant => True) /= MA.Done
                     then
                        Reply_4W (From, Label, [VV.Status_Unavailable, 1, 0, 0]);
                        return;
                     end if;
                  end if;
                  Msg.tag := (label => Label, length => 4, protocol => 0, ipc => <>, reserved => 0);
                  Msg.words := [VV.Status_OK, VV.Submit_Buf_Bytes, 0, 0];
                  Res := HIPC.Reply_With
                    (From, Msg, [1 => HIPC.Copied (MO.Copy (venusSubmitMem (Sess), H.Read_Write))]);
                  if Res.Outcome = HIPC.Refused then
                     Reply_4W (From, Label, [VV.Status_Unavailable, 1, 0, 0]);
                  end if;
               end;

            when VV.Op_Venus_Create_Blob =>
               if Req.words (0) /= 1 or else not venusState.Sessions (Sess).Ctx_Created then
                  Reply_4W (From, Label, [VV.Status_Bad_State, 1, 0, 0]);
                  return;
               end if;
               declare
                  Blob_Mem   : constant Unsigned_32 := Unsigned_32 (Req.words (1) and 16#FFFF_FFFF#);
                  Blob_Flags : constant Unsigned_32 := Unsigned_32 (Shift_Right (Req.words (1), 32));
                  Req_Size   : constant Unsigned_64 := Req.words (2);
                  Blob_Id    : constant Unsigned_64 := Req.words (3);
                  Aligned    : Unsigned_64;
                  OK         : Boolean;
                  Slot       : Natural;
                  Res_Id     : Unsigned_32;
                  Ctx_Id     : constant Unsigned_32 := venusState.Sessions (Sess).Ctx_Id;
               begin
                  if Req_Size = 0 or else Req_Size > 128 * 1024 * 1024
                    or else Blob_Mem /= VV.BLOB_MEM_HOST3D
                  then
                     Reply_4W (From, Label, [VV.Status_Bad_Request, 1, 0, 0]);
                     return;
                  end if;
                  Aligned := ((Req_Size + VV.Page_Bytes - 1) / VV.Page_Bytes) * VV.Page_Bytes;
                  VV.Alloc_Resource (venusState, Sess, Ctx_Id, Blob_Flags, Aligned, OK, Slot, Res_Id);
                  if not OK then
                     Reply_4W (From, Label, [VV.Status_Unavailable, 1, 0, 0]);
                     return;
                  end if;
                  vzero (VENUS_SYNC_CMD_OFF, 56);
                  vput32 (VENUS_SYNC_CMD_OFF, VV.CMD_RESOURCE_CREATE_BLOB);
                  vput32 (VENUS_SYNC_CMD_OFF + 16, Ctx_Id);
                  vput32 (VENUS_SYNC_CMD_OFF + 24, Res_Id);
                  vput32 (VENUS_SYNC_CMD_OFF + 28, Blob_Mem);
                  vput32 (VENUS_SYNC_CMD_OFF + 32, Blob_Flags);
                  vput32 (VENUS_SYNC_CMD_OFF + 36, 0); -- nr_entries = 0 (HOST3D)
                  vput64 (VENUS_SYNC_CMD_OFF + 40, Blob_Id);
                  vput64 (VENUS_SYNC_CMD_OFF + 48, Aligned);
                  if not Venus_Submit_Sync (56, 24, VV.RESP_OK_NODATA) then
                     venusState.Resources (Slot) := (others => <>);
                     Reply_4W (From, Label, [VV.Status_Unavailable, 1, 0, 0]);
                     return;
                  end if;
                  --  Attach resource to Venus context.
                  vzero (VENUS_SYNC_CMD_OFF, 32);
                  vput32 (VENUS_SYNC_CMD_OFF, VV.CMD_CTX_ATTACH_RESOURCE);
                  vput32 (VENUS_SYNC_CMD_OFF + 16, Ctx_Id);
                  vput32 (VENUS_SYNC_CMD_OFF + 24, Res_Id);
                  if not Venus_Submit_Sync (32, 24, VV.RESP_OK_NODATA) then
                     Venus_Destroy_Resource_At (Slot);
                     Reply_4W (From, Label, [VV.Status_Unavailable, 1, 0, 0]);
                     return;
                  end if;
                  venusState.Sessions (Sess).Charged_Bytes :=
                    venusState.Sessions (Sess).Charged_Bytes + Aligned;
                  Reply_4W (From, Label, [VV.Status_OK, Unsigned_64 (Res_Id), Aligned, 0]);
               end;

            when VV.Op_Venus_Map_Blob =>
               if Req.words (0) /= 1 then
                  Reply_4W (From, Label, [VV.Status_Bad_Request, 1, 0, 0]);
                  return;
               end if;
               declare
                  Res_Id : constant Unsigned_32 := Unsigned_32 (Req.words (1) and 16#FFFF_FFFF#);
                  Slot   : constant Natural := VV.Find_Resource (venusState, Sess, Res_Id);
               begin
                  if Slot = 0
                    or else (venusState.Resources (Slot).Blob_Flags and VV.BLOB_FLAG_USE_MAPPABLE) = 0
                  then
                     Reply_4W (From, Label, [VV.Status_Bad_Request, 1, 0, 0]);
                     return;
                  end if;
                  declare
                     R : VV.Resource_Record renames venusState.Resources (Slot);
                     Pages : constant Natural := Natural (R.Aligned_Bytes / VV.Page_Bytes);
                     OK : Boolean;
                     First_Page : Natural;
                     Host_Off : Unsigned_64;
                     Host_Phys : Unsigned_64;
                     Msg : Message := NULL_MESSAGE;
                     Res : HIPC.Reply_Result;
                  begin
                     if not R.Hostmem_Mapped then
                        VV.Alloc_Hostmem (venusState, Pages, OK, First_Page);
                        if not OK then
                           Reply_4W (From, Label, [VV.Status_Unavailable, 1, 0, 0]);
                           return;
                        end if;
                        Host_Off := Unsigned_64 (First_Page) * VV.Page_Bytes;
                        vzero (VENUS_SYNC_CMD_OFF, 40);
                        vput32 (VENUS_SYNC_CMD_OFF, VV.CMD_RESOURCE_MAP_BLOB);
                        vput32 (VENUS_SYNC_CMD_OFF + 16, R.Ctx_Id);
                        vput32 (VENUS_SYNC_CMD_OFF + 24, R.Res_Id);
                        vput64 (VENUS_SYNC_CMD_OFF + 32, Host_Off);
                        if not Venus_Submit_Sync (40, 32, VV.RESP_OK_MAP_INFO) then
                           VV.Free_Hostmem (venusState, First_Page, Pages);
                           Reply_4W (From, Label, [VV.Status_Unavailable, 1, 0, 0]);
                           return;
                        end if;
                        R.Hostmem_Mapped := True;
                        R.Hostmem_Page := First_Page;
                        R.Hostmem_Pages := Pages;
                        R.Map_Info := vget32 (VENUS_SYNC_RESP_OFF + 24);
                     end if;
                     Host_Off := Unsigned_64 (R.Hostmem_Page) * VV.Page_Bytes;
                     Host_Phys := venusState.Hostmem_Phys + Host_Off;
                     Msg.tag := (label => Label, length => 4, protocol => 0, ipc => <>, reserved => 0);
                     Msg.words := [VV.Status_OK, Host_Phys, Host_Off, Unsigned_64 (R.Map_Info)];
                     Res := HIPC.Reply_With
                       (From, Msg,
                        [1 => HIPC.Copied
                           (H.Narrowed (Startup.Hostmem.Value, H.Read_Write,
                                        Host_Phys, R.Aligned_Bytes))]);
                     if Res.Outcome = HIPC.Refused then
                        Reply_4W (From, Label, [VV.Status_Unavailable, 1, 0, 0]);
                     end if;
                  end;
               end;

            when VV.Op_Venus_Destroy_Resource =>
               if Req.words (0) /= 1 then
                  Reply_4W (From, Label, [VV.Status_Bad_Request, 1, 0, 0]);
                  return;
               end if;
               declare
                  Res_Id : constant Unsigned_32 := Unsigned_32 (Req.words (1) and 16#FFFF_FFFF#);
                  Slot   : constant Natural := VV.Find_Resource (venusState, Sess, Res_Id);
               begin
                  if Slot /= 0 then
                     Venus_Destroy_Resource_At (Slot);
                  end if;
                  Reply_4W (From, Label, [VV.Status_OK, 0, 0, 0]);
               end;

            when VV.Op_Venus_Submit_3D =>
               if Req.words (0) /= 1 or else not venusState.Sessions (Sess).Ctx_Created then
                  Reply_4W (From, Label, [VV.Status_Bad_State, 1, 0, 0]);
                  return;
               end if;
               if venusState.Exclusive_Owner /= 0 and then venusState.Exclusive_Owner /= Sess then
                  Reply_4W (From, Label, [VV.Status_Busy, 0, 0, 0]);
                  return;
               end if;
               declare
                  Cs_Size    : constant Unsigned_64 := Req.words (1);
                  Ring_Idx   : constant Unsigned_64 := Req.words (2);
                  Want_Fence : constant Boolean := (Req.words (3) /= 0);
                  Ctx_Id     : constant Unsigned_32 := venusState.Sessions (Sess).Ctx_Id;
                  Src_Off    : constant Storage_Offset :=
                    VENUS_SUBMIT_BUF_BASE + Storage_Offset (Sess - 1) * Storage_Offset (VV.Submit_Buf_Bytes);
                  Fence      : Unsigned_64 := 0;
               begin
                  if Cs_Size > VV.Submit_Buf_Bytes or else Ring_Idx >= Unsigned_64 (VV.Max_Timelines) then
                     Reply_4W (From, Label, [VV.Status_Bad_Request, 1, 0, 0]);
                     return;
                  end if;
                  if Want_Fence then
                     Fence := venusNextFence;
                     venusNextFence := venusNextFence + 1;
                  end if;
                  if not Want_Fence or else Ring_Idx = 0 then
                     vzero (VENUS_SYNC_CMD_OFF, 32);
                     vput32 (VENUS_SYNC_CMD_OFF, VV.CMD_SUBMIT_3D);
                     if Want_Fence then
                        vput32 (VENUS_SYNC_CMD_OFF + 4,
                                VV.VIRTIO_GPU_FLAG_FENCE or VV.VIRTIO_GPU_FLAG_INFO_RING_IDX);
                        vput64 (VENUS_SYNC_CMD_OFF + 8, Fence);
                     end if;
                     vput32 (VENUS_SYNC_CMD_OFF + 16, Ctx_Id);
                     vput8 (VENUS_SYNC_CMD_OFF + 20, Unsigned_8 (Ring_Idx));
                     vput32 (VENUS_SYNC_CMD_OFF + 24, Unsigned_32 (Cs_Size));
                     if Cs_Size > 0 then
                        for I in 0 .. Storage_Offset (Cs_Size) - 1 loop
                           vput8 (VENUS_SYNC_CMD_OFF + 32 + I, vget8 (Src_Off + I));
                        end loop;
                     end if;
                     if not Venus_Submit_Sync (32 + Unsigned_32 (Cs_Size), 24, VV.RESP_OK_NODATA) then
                        Reply_4W (From, Label, [VV.Status_Unavailable, 1, 0, 0]);
                        return;
                     end if;
                     if Want_Fence and then Fence > venusState.Sessions (Sess).Completed (0) then
                        venusState.Sessions (Sess).Completed (0) := Fence;
                     end if;
                     Reply_4W (From, Label, [VV.Status_OK, Fence, 1, 0]);
                  else
                     --  Async GPU queue timeline fence: find free slot 0..3.
                     declare
                        Slot : Integer := -1;
                        Start_Ms : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
                        Ignore_S : Unsigned_64;
                     begin
                        loop
                           collectCommands;
                           for K in venusAsync'Range loop
                              if not venusAsync (K).Busy then
                                 Slot := K;
                                 exit;
                              end if;
                           end loop;
                           exit when Slot >= 0;
                           exit when CuBit.Monotonic.Milliseconds - Start_Ms >= 5_000;
                           Ignore_S := CuBit.Waits.Sleep_For (1);
                        end loop;
                        if Slot < 0 then
                           Reply_4W (From, Label, [VV.Status_Unavailable, 1, 0, 0]);
                           return;
                        end if;
                        declare
                           Cmd_Off  : constant Storage_Offset :=
                             VENUS_ASYNC_BASE_OFF + Storage_Offset (Slot) * VENUS_ASYNC_SLOT_STRIDE;
                           Resp_Off : constant Storage_Offset := Cmd_Off + VENUS_ASYNC_RESP_REL;
                           Desc_Id  : constant Natural := 8 + Slot * 2;
                        begin
                           vzero (Cmd_Off, 32);
                           vzero (Resp_Off, 24);
                           vput32 (Cmd_Off, VV.CMD_SUBMIT_3D);
                           vput32 (Cmd_Off + 4,
                                   VV.VIRTIO_GPU_FLAG_FENCE or VV.VIRTIO_GPU_FLAG_INFO_RING_IDX);
                           vput64 (Cmd_Off + 8, Fence);
                           vput32 (Cmd_Off + 16, Ctx_Id);
                           vput8 (Cmd_Off + 20, Unsigned_8 (Ring_Idx));
                           vput32 (Cmd_Off + 24, Unsigned_32 (Cs_Size));
                           if Cs_Size > 0 then
                              for I in 0 .. Storage_Offset (Cs_Size) - 1 loop
                                 vput8 (Cmd_Off + 32 + I, vget8 (Src_Off + I));
                              end loop;
                           end if;
                           venusAsync (Slot) :=
                             (Busy     => True,
                              Session  => Sess,
                              Ring_Idx => Natural (Ring_Idx),
                              Fence    => Fence);
                           descs (Desc_Id) :=
                             (addr  => venusDmaPhys + Unsigned_64 (Cmd_Off),
                              len   => 32 + Unsigned_32 (Cs_Size),
                              flags => VRING_DESC_F_NEXT,
                              next  => Unsigned_16 (Desc_Id + 1));
                           descs (Desc_Id + 1) :=
                             (addr  => venusDmaPhys + Unsigned_64 (Resp_Off),
                              len   => 24,
                              flags => VRING_DESC_F_WRITE,
                              next  => 0);
                           avail.ring (Natural (avail.idx mod Unsigned_16 (QUEUE_SIZE))) :=
                             Unsigned_16 (Desc_Id);
                           CuBit.Barriers.Full_Barrier;
                           avail.idx := avail.idx + 1;
                           CuBit.Barriers.Full_Barrier;
                           notifyQueue;
                           Reply_4W (From, Label, [VV.Status_OK, Fence, 0, 0]);
                        end;
                     end;
                  end if;
               end;

            when VV.Op_Venus_Wait_Fence =>
               if Req.words (0) /= 1 then
                  Reply_4W (From, Label, [VV.Status_Bad_Request, 1, 0, 0]);
                  return;
               end if;
               declare
                  Ring_Idx   : constant Unsigned_64 := Req.words (1);
                  Fence_Id   : constant Unsigned_64 := Req.words (2);
                  Timeout_Ms : constant Unsigned_64 := Unsigned_64'Min (Req.words (3), 100);
                  Start_Ms   : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
                  Polls      : Natural := 0;
                  Ignore_S   : Unsigned_64;
               begin
                  if Ring_Idx >= Unsigned_64 (VV.Max_Timelines) then
                     Reply_4W (From, Label, [VV.Status_Bad_Request, 1, 0, 0]);
                     return;
                  end if;
                  loop
                     collectCommands;
                     if venusState.Sessions (Sess).Completed (Natural (Ring_Idx)) >= Fence_Id then
                        Reply_4W (From, Label, [VV.Status_OK, 1, 0, 0]);
                        return;
                     end if;
                     exit when Timeout_Ms = 0
                       or else CuBit.Monotonic.Milliseconds - Start_Ms >= Timeout_Ms;
                     if Polls < 4_000 then
                        Polls := Polls + 1;
                        CuBit.Barriers.Pause;
                     else
                        Ignore_S := CuBit.Waits.Sleep_For (1);
                     end if;
                  end loop;
                  Reply_4W (From, Label, [VV.Status_OK, 0, 0, 0]);
               end;

            when others =>
               Reply_4W (From, Label, [VV.Status_Bad_Request, 1, 0, 0]);
         end case;
      end;
   end Handle_Venus_Request;

   procedure handleRequest (from : Process_ID; incoming : Message) is
      request : Message := incoming;
      replyMsg : Message := NULL_MESSAGE;
      ignore : Unsigned_64;
   begin
      if request.tag.label in 16#0A20# .. 16#0A4F# then
         Handle_Venus_Request (from, request);
         return;
      end if;
      if request.tag.label = OD.Code (OD.GPU_Backend, OD.Get_Catalog) or else
         request.tag.label = OD.Code (OD.GPU_Backend, OD.Get_Description)
      then
         replyMsg := CuBit.Desktop_Messages.From_Wire (OD.Respond
           (OD.GPU_Backend, scanouts, modeRevision,
            CuBit.Desktop_Messages.To_Wire (request)));
         ignore := reply (from, replyMsg);
         return;
      end if;
      if request.tag.label = OM.Code (OD.GPU_Backend, OM.Watch) then
         declare
            package HIPC renames CuBit.Handles.IPC;
            package N renames CuBit.Handles.Notifications;
            D : constant OM.Revision_Decoding :=
              OM.Decode_Watch (OD.GPU_Backend, CuBit.Desktop_Messages.To_Wire (request));
         begin
            if HIPC.Offers (request) then
               declare
                  Taken : constant HIPC.Received_Handles := HIPC.Take_Offered (from, 1);
                  Accepted : HIPC.Accepted_Waker;
                  Ignore_Close : Boolean;
                  Ignore_C : HIPC.Close_Result;
                  pragma Unreferenced (Ignore_Close, Ignore_C);
               begin
                  if Taken.Count = 1 then
                     Accepted := HIPC.Accept_Waker (HIPC.Carried_At (Taken, 1));
                     if Accepted.OK then
                        if N.Valid (watchWaker) then
                           Ignore_Close := N.Close (watchWaker);
                        end if;
                        watchWaker := Accepted.Value;
                     else
                        Ignore_C := HIPC.Close (HIPC.Carried_At (Taken, 1));
                     end if;
                  end if;
               end;
               if not D.Valid then
                  replyMsg.tag := (label => request.tag.label, length => 1,
                                   protocol => 0, ipc => <>, reserved => 0);
                  replyMsg.words (0) := GPU_ERR_UNSUPPORTED;
               else
                  replyMsg := CuBit.Desktop_Messages.From_Wire
                    (OM.Encode_Watch (OD.GPU_Backend, modeRevision));
               end if;
               ignore := reply (from, replyMsg);
               return;
            end if;
            if not D.Valid then
               replyMsg.tag := (label => request.tag.label, length => 1,
                                protocol => 0, ipc => <>, reserved => 0);
               replyMsg.words (0) := GPU_ERR_UNSUPPORTED;
            elsif D.Value /= modeRevision then
               replyMsg := CuBit.Desktop_Messages.From_Wire
                 (OM.Encode_Watch (OD.GPU_Backend, modeRevision));
            else
               --  One watcher: a newer watch supersedes (and answers) an
               --  older one, so no saved reply is ever stranded.
               answerWatch;
               if Keep (Watch_Reply) then
                  watchArmed := True;
                  return; -- answered on the next revision
               end if;
               replyMsg.tag := (label => request.tag.label, length => 1,
                                protocol => 0, ipc => <>, reserved => 0);
               replyMsg.words (0) := GPU_ERR_BAD_STATE;
            end if;
            ignore := reply (from, replyMsg);
            return;
         end;
      end if;
      if request.tag.length /= 4 or else request.tag.protocol /= 0 or else
        request.tag.reserved > Unsigned_16 (Head_Index'Last) or else
        not readyHeads (Natural (request.tag.reserved))
      then
         replyMsg.tag := (label => request.tag.label, length => 1,
                          protocol => 0, ipc => <>, reserved => 0);
         replyMsg.words (0) := GPU_ERR_UNSUPPORTED;
         ignore := reply (from, replyMsg);
         return;
      end if;
      selectedHead := Natural (request.tag.reserved);
      request.tag.reserved := 0;
      if request.tag.label = OM.Code (OD.GPU_Backend, OM.Set_Mode) then
         declare
            D : constant OM.Request_Decoding :=
              OM.Decode_Set_Mode (OD.GPU_Backend, CuBit.Desktop_Messages.To_Wire (request));
            Result : OM.Mode_Result :=
              (OM.DP.Invalid_Request,
               (OD.Extent (Frame_Width (selectedHead)), OD.Extent (Frame_Height (selectedHead))));
            Head : constant Head_Index := selectedHead;
         begin
            if D.Valid then
               applyMode (Head, D.Value, Result);
            end if;
            selectedHead := Head;
            ignore := reply (from, CuBit.Desktop_Messages.From_Wire
              (OM.Encode_Result (OD.GPU_Backend, Result)));
            return;
         end;
      end if;
      --  DISP-016: the head's listed modes and its monitor's identity.
      if request.tag.label = OM.Code (OD.GPU_Backend, OM.List_Mode) then
         declare
            Wanted : constant OM.Index_Decoding :=
              OM.Decode_List_Request (OD.GPU_Backend, CuBit.Desktop_Messages.To_Wire (request));
            M : Head_Monitor renames monitors (selectedHead);
         begin
            replyMsg.tag := (label => request.tag.label, length => 1,
                             protocol => 0, ipc => <>, reserved => 0);
            replyMsg.words (0) := GPU_ERR_UNSUPPORTED;
            if Wanted.Valid and then M.Known and then M.Modes /= null and then
              M.Modes.Count <= Natural (OM.Mode_Count'Last) and then
              Natural (Wanted.Value) <= M.Modes.Count
            then
               declare
                  Item : CuBit.Monitor_EDID.Catalog.Mode renames M.Modes.Items (Natural (Wanted.Value));
               begin
                  replyMsg := CuBit.Desktop_Messages.From_Wire (OM.Encode_Listing
                    (OD.GPU_Backend,
                     (Index => Wanted.Value, Count => OM.Mode_Count (M.Modes.Count),
                      Item => ((OD.Extent (Item.Timing.Width), OD.Extent (Item.Timing.Height)),
                               Listed_Refresh (Item.Timing),
                               OM.Kilohertz (Unsigned_32 (Item.Timing.Clock) * 10),
                               Verdict_Of (Item.Timing), Item.Preferred,
                               Natural (Wanted.Value) = Current_Mode (selectedHead)))));
               end;
            end if;
            ignore := reply (from, replyMsg);
            return;
         end;
      end if;
      if request.tag.label = OM.Code (OD.GPU_Backend, OM.Identify) then
         declare
            M : Head_Monitor renames monitors (selectedHead);
            Item : OM.Monitor_Identity;
         begin
            replyMsg.tag := (label => request.tag.label, length => 1,
                             protocol => 0, ipc => <>, reserved => 0);
            replyMsg.words (0) := GPU_ERR_UNSUPPORTED;
            if M.Known and then CuBit.Desktop_Messages.To_Wire (request) = OM.Identify_Request (OD.GPU_Backend) then
               for I in 1 .. 3 loop
                  if M.Identity.Vendor (I) in 'A' .. 'Z' then
                     Item.Vendor (I) := M.Identity.Vendor (I);
                  end if;
               end loop;
               Item.Product := M.Identity.Product;
               Item.Serial := M.Identity.Serial;
               Item.Name_Last := M.Identity.Name.Length;
               for I in 1 .. M.Identity.Name.Length loop
                  Item.Name (I) := (if M.Identity.Name.Text (I) in OM.Name_Character
                                    then M.Identity.Name.Text (I) else '?');
               end loop;
               replyMsg := CuBit.Desktop_Messages.From_Wire (OM.Encode_Identity (OD.GPU_Backend, Item));
            end if;
            ignore := reply (from, replyMsg);
            return;
         end;
      end if;
      --  Cursor planes use their own queue and transfer slot: they never
      --  wait for, or disturb, a presentation in flight on the head.
      if request.tag.label in GP.Code (GP.Query) .. GP.Code (GP.Hide_Plane) then
         declare
            Wire : constant CuBit.Display_Protocol.Wire_Message :=
              CuBit.Desktop_Messages.To_Wire (request);
            C : Cursor_State renames cursors (selectedHead);
            Result : CuBit.Display_Protocol.Wire_Message;
            function Status (Kind : GP.Operation; Item : GP.Status)
              return CuBit.Display_Protocol.Wire_Message
              renames GP.Encode_Status;
         begin
            if request.tag.label = GP.Code (GP.Query) then
               declare
                  D : constant GP.Plane_Decoding := GP.Decode_Plane (GP.Query, Wire);
               begin
                  if D.Valid and then D.Value = CURSOR_PLANE and then C.Ready then
                     Result := GP.Encode (GP.Description'
                       (Count => CURSOR_PLANES,
                        Descriptor =>
                          (Kinds => [DPL.Cursor => True, others => False],
                           Formats => [DPL.ARGB8888 => True, others => False],
                           Max_Width => CURSOR_EXTENT,
                           Max_Height => CURSOR_EXTENT,
                           Scaler => False, Z => CURSOR_Z,
                           --  QEMU draws it as the host pointer image.
                           Host_Pointer => True)));
                  else
                     Result := Status (GP.Query, GP.Unsupported);
                  end if;
               end;
            elsif request.tag.label = GP.Code (GP.Map_Plane) then
               declare
                  package MO renames CuBit.Handles.Memory_Objects;
                  package MA renames Memory_Object_ABI;
                  package HIPC renames CuBit.Handles.IPC;
                  use type MA.Outcome;
                  D : constant GP.Plane_Decoding := GP.Decode_Plane (GP.Map_Plane, Wire);
                  Granted : Boolean := False;
                  Reply_Res : HIPC.Reply_Result;
                  pragma Unreferenced (Reply_Res);
               begin
                  if D.Valid and then D.Value = CURSOR_PLANE and then C.Ready then
                     if not Cursor_Mem (selectedHead).Live then
                        Granted :=
                          MO.Wrap_Owned
                            (MO.Own_Process,
                             DMA_BASE + cursorImageOffset (selectedHead),
                             CURSOR_IMAGE_BYTES / 4096,
                             Writable => True,
                             Item => Cursor_Mem (selectedHead).Mem,
                             Grant => True) = MA.Done;
                        Cursor_Mem (selectedHead).Live := Granted;
                     else
                        Granted := True;
                     end if;
                  end if;
                  if Granted then
                     Result := GP.Encode (GP.Buffer'(CURSOR_EXTENT, CURSOR_EXTENT));
                     Reply_Res := HIPC.Reply_With
                       (from, CuBit.Desktop_Messages.From_Wire (Result),
                        [1 => HIPC.Copied (MO.Copy (Cursor_Mem (selectedHead).Mem,
                                                    CuBit.Handles.Read_Write))]);
                     return;
                  else
                     Result := Status (GP.Map_Plane, GP.Bad_State);
                  end if;
               end;
            elsif request.tag.label = GP.Code (GP.Show_Plane) then
               declare
                  D : constant GP.Show_Decoding := GP.Decode_Show (Wire);
               begin
                  if D.Valid and then D.Value.Plane = CURSOR_PLANE and then
                    C.Ready and then cursorTransfer.Phase = Idle and then
                    Keep (Cursor_Reply)
                  then
                     cursorTransfer := (Phase => Transfer, Head => selectedHead,
                                        Show => D.Value, others => <>);
                     issueCursorTransfer;
                     return; -- answered when the upload completes
                  end if;
                  Result := Status (GP.Show_Plane, GP.Bad_State);
               end;
            elsif request.tag.label = GP.Code (GP.Move_Plane) then
               declare
                  D : constant GP.Move_Decoding := GP.Decode_Move (Wire);
               begin
                  if D.Valid and then D.Value.Plane = CURSOR_PLANE and then
                    C.Defined and then not cursorFaulted
                  then
                     C.Position := D.Value.At_Position;
                     C.Dirty := True;
                     flushCursors;
                     Result := Status (GP.Move_Plane, GP.Accepted);
                  else
                     Result := Status (GP.Move_Plane, GP.Bad_State);
                  end if;
               end;
            else
               declare
                  D : constant GP.Plane_Decoding := GP.Decode_Plane (GP.Hide_Plane, Wire);
               begin
                  if D.Valid and then D.Value = CURSOR_PLANE and then
                    C.Ready and then not cursorFaulted
                  then
                     C.Defined := False;
                     C.Kind := CMD_UPDATE_CURSOR;
                     C.Dirty := True;
                     flushCursors;
                     Result := Status (GP.Hide_Plane, GP.Accepted);
                  else
                     Result := Status (GP.Hide_Plane, GP.Bad_State);
                  end if;
               end;
            end if;
            ignore := reply (from, CuBit.Desktop_Messages.From_Wire (Result));
            return;
         end;
      end if;
      if Pending (selectedHead).Phase /= Idle and then
        request.tag.label not in OP_GPU_GET_INFO | OP_GPU_GET_STATUS
      then
         replyMsg.tag := (label => request.tag.label, length => 1,
                          protocol => 0, ipc => <>, reserved => 0);
         replyMsg.words (0) := GPU_ERR_BAD_STATE;
         ignore := reply (from, replyMsg);
         return;
      end if;
      case request.tag.label is
         when OP_GPU_GET_INFO =>
            replyMsg.tag := (label => OP_GPU_GET_INFO,
                             length => 4, protocol => 0, ipc => <>, reserved => 0);
            replyMsg.words (0) := Unsigned_64 (Frame_Width (selectedHead));
            replyMsg.words (1) := Unsigned_64 (Frame_Height (selectedHead));
            replyMsg.words (2) := Unsigned_64 (Frame_Width (selectedHead)) * 4;
            replyMsg.words (3) := 32;

         when OP_GPU_GET_STATUS =>
            replyMsg.tag := (label => OP_GPU_GET_STATUS,
                             length => 4, protocol => 0, ipc => <>, reserved => 0);
            replyMsg.words (0) :=
              (if Pending (selectedHead).Phase = Quarantined
               then GPU_ERR_BAD_STATE else GPU_OK);
            replyMsg.words (1) :=
              (if Pending (selectedHead).Phase = Quarantined then 0 else 1);
            replyMsg.words (2) := Unsigned_64 (Frame_Width (selectedHead));
            replyMsg.words (3) := Unsigned_64 (Frame_Height (selectedHead));

         when OP_GPU_MAP_FRAMEBUFFER =>
            declare
               package MO renames CuBit.Handles.Memory_Objects;
               package MA renames Memory_Object_ABI;
               package HIPC renames CuBit.Handles.IPC;
               use type MA.Outcome;
               bufferIndexRaw : constant Unsigned_64 := request.words (0);
               bufferIndex : Buffer_Index := 0;
               pages : constant MA.Page_Count :=
                  MA.Page_Count ((Unsigned_64 (Frame_Bytes (selectedHead)) + 4095) / 4096);
               grantOk : Boolean := False;
               --  Word 1: 1 asks for a forwardable CAP_MEMORY (UI-020: display.svc
               --  forwards a copy to the compositor); 0 an ordinary Read_Write copy.
               Forwardable : constant Boolean := request.words (1) = GPU_MAP_FORWARDABLE;
               Sent_Mem : MO.Memory := MO.No_Memory;
               Ignore_R : MA.Outcome;
               Ignore_B : Boolean;
               Reply_Res : HIPC.Reply_Result;
               pragma Unreferenced (Ignore_R, Ignore_B, Reply_Res);
            begin
               replyMsg.tag := (label => OP_GPU_MAP_FRAMEBUFFER,
                                length => 4, protocol => 0, ipc => <>, reserved => 0);
               if bufferIndexRaw <= Unsigned_64 (Buffer_Index'Last) and then
                 request.words (1) in 0 | GPU_MAP_FORWARDABLE and then
                 request.words (2) = 0 and then request.words (3) = 0
               then
                  bufferIndex := Natural (bufferIndexRaw);
                  if Forwardable then
                     --  One forwardable object per buffer: a newer one (display
                     --  restarted) revokes and replaces the previous.
                     if Lent (selectedHead, bufferIndex).Live then
                        Ignore_R := MO.Revoke (Lent (selectedHead, bufferIndex).Mem);
                        Ignore_B := MO.Close (Lent (selectedHead, bufferIndex).Mem);
                        Lent (selectedHead, bufferIndex) := (others => <>);
                     end if;
                     grantOk :=
                       MO.Wrap_Owned
                         (MO.Own_Process,
                          DMA_BASE + framebufferOffset (bufferIndex),
                          pages, Writable => True,
                          Item => Lent (selectedHead, bufferIndex).Mem,
                          Grant => True) = MA.Done;
                     Lent (selectedHead, bufferIndex).Live := grantOk;
                     Sent_Mem := Lent (selectedHead, bufferIndex).Mem;
                  else
                     if Scanout (selectedHead, bufferIndex).Live then
                        Ignore_B := MO.Close (Scanout (selectedHead, bufferIndex).Mem);
                        Scanout (selectedHead, bufferIndex) := (others => <>);
                     end if;
                     grantOk :=
                       MO.Wrap_Owned
                         (MO.Own_Process,
                          DMA_BASE + framebufferOffset (bufferIndex),
                          pages, Writable => True,
                          Item => Scanout (selectedHead, bufferIndex).Mem,
                          Grant => True) = MA.Done;
                     Scanout (selectedHead, bufferIndex).Live := grantOk;
                     Sent_Mem := Scanout (selectedHead, bufferIndex).Mem;
                  end if;
               else
                  grantOk := False;
               end if;
               if grantOk then
                  replyMsg.words (0) := Unsigned_64 (bufferIndex) + 1;
                  replyMsg.words (1) := 0;
                  replyMsg.words (2) := Unsigned_64 (Frame_Width (selectedHead)) or
                     Shift_Left (Unsigned_64 (Frame_Height (selectedHead)), 32);
                  replyMsg.words (3) := Unsigned_64 (Frame_Width (selectedHead)) * 4;
                  Reply_Res := HIPC.Reply_With
                    (from, replyMsg,
                     [1 => HIPC.Copied
                        (MO.Copy (Sent_Mem,
                                  (if Forwardable
                                   then (Read | Write | Grant => True, others => False)
                                   else CuBit.Handles.Read_Write)))]);
                  return;
               else
                  replyMsg.tag.length := 1;
                  replyMsg.words (0) := GPU_ERR_BAD_STATE;
               end if;
            end;

         when OP_GPU_PRESENT_BUFFER =>
            declare
               bufferIndexRaw : constant Unsigned_64 := request.words (0);
               bufferIndex : Buffer_Index := 0;
               packedXY : constant Unsigned_64 := request.words (1);
               packedWH : constant Unsigned_64 := request.words (2);
            begin
               replyMsg.tag := (label => OP_GPU_PRESENT_BUFFER,
                                length => 1, protocol => 0, ipc => <>, reserved => 0);
               if bufferIndexRaw > Unsigned_64 (Buffer_Index'Last) or else request.words (3) /= 0 or else
                 (packedXY and 16#FFFF_FFFF#) >= Unsigned_64 (Frame_Width (selectedHead)) or else
                 Shift_Right (packedXY, 32) >= Unsigned_64 (Frame_Height (selectedHead)) or else
                 (packedWH and 16#FFFF_FFFF#) not in 1 .. Unsigned_64 (Frame_Width (selectedHead)) or else
                 Shift_Right (packedWH, 32) not in 1 .. Unsigned_64 (Frame_Height (selectedHead))
               then
                  replyMsg.words (0) := GPU_ERR_UNSUPPORTED;
               else
                  bufferIndex := Natural (bufferIndexRaw);
                  if Keep (Head_Replies (selectedHead)) then
                     Pending (selectedHead) :=
                       (Phase => Transfer, Buffer => bufferIndex,
                        X => Natural (packedXY and 16#FFFF_FFFF#),
                        Y => Natural (Shift_Right (packedXY, 32)),
                        W => Natural (packedWH and 16#FFFF_FFFF#),
                        H => Natural (Shift_Right (packedWH, 32)),
                        Clearing => False, Label => OP_GPU_PRESENT_BUFFER,
                        Armed_Us => CuBit.Monotonic.Microseconds,
                        others => <>);
                     Pending (selectedHead).W := Natural'Min
                       (Pending (selectedHead).W, Natural (Frame_Width (selectedHead)) - Pending (selectedHead).X);
                     Pending (selectedHead).H := Natural'Min
                       (Pending (selectedHead).H, Natural (Frame_Height (selectedHead)) - Pending (selectedHead).Y);
                     issueCommand (selectedHead);
                     return; -- saved reply consumed only by completion/failure
                  end if;
                  replyMsg.words (0) := GPU_ERR_BAD_STATE;
               end if;
            end;

         when OP_GPU_CLEAR =>
            replyMsg.tag := (label => OP_GPU_CLEAR,
                             length => 1, protocol => 0, ipc => <>, reserved => 0);
            if GPU_Test_Policy.Reject_Client_Clear and then
              Test_Startup_Clear_Seen (selectedHead)
            then
               debugPrint ("virtio-gpu: injected clear rejection head" & selectedHead'Image & LF);
            elsif Keep (Head_Replies (selectedHead)) then
               if GPU_Test_Policy.Reject_Client_Clear then
                  Test_Startup_Clear_Seen (selectedHead) := True;
               end if;
               for B in Buffer_Index loop
                  clearFb (B, Unsigned_32 (request.words (0) and 16#FFFF_FFFF#));
               end loop;
               Pending (selectedHead) :=
                 (Phase => Transfer, Buffer => Buffer_Index'Last, X => 0, Y => 0,
                  W => Natural (Frame_Width (selectedHead)), H => Natural (Frame_Height (selectedHead)),
                  Clearing => True, Label => OP_GPU_CLEAR, others => <>);
               issueCommand (selectedHead);
               return;
            end if;
            replyMsg.words (0) := GPU_ERR_BAD_STATE;

         when others =>
            replyMsg.tag := (label => request.tag.label,
                             length => 1, protocol => 0, ipc => <>, reserved => 0);
            replyMsg.words (0) := GPU_ERR_UNSUPPORTED;
      end case;

      ignore := reply (from, replyMsg);
   end handleRequest;

   procedure Probe_Virtio_GPU
     (Present   : out Boolean;
      IRQ       : out CuBit.Handles.Interrupt;
      IRQ_Count : out Positive)
   is
   begin
      Present   := False;
      IRQ       := CuBit.Handles.No_Interrupt;
      IRQ_Count := 1;

      debugPrint ("virtio-gpu: starting" & LF);

      trace ("read launch configuration");
      --  devmgr's typed launch configuration for this driver alone.
      declare
         Configuration : Launch_Configuration.Virtio_GPU_Configuration;
         Configured : Boolean;
      begin
         CuBit.Launch_Configurations.Get (Configuration, Configured);
         if not Configured then
            fail ("missing launch configuration");
            return;
         end if;
         barPhys := Configuration.Registers;
         dmaPhys := Configuration.DMA;
         secondDmaPhys := Configuration.Second_DMA;
         dmaBytes := Configuration.DMA_Bytes;
         commonOff := Configuration.Common_Offset;
         notifyOff := Configuration.Notify_Offset;
         isrOff := Configuration.ISR_Offset;
         deviceOff := Configuration.Device_Offset;
         notifyMult := Configuration.Notify_Multiplier;
         gpuPrimary := Configuration.Boot_Display;
      end;
      debugPrint ("virtio-gpu: bar=");
      printDec (barPhys);
      debugPrint (" dma=");
      printDec (dmaPhys);
      debugPrint (" common_off=");
      printDec (commonOff);
      debugPrint (" notify_off=");
      printDec (notifyOff);
      debugPrint (" notify_mult=");
      printDec (notifyMult);
      debugPrint (" primary=");
      if gpuPrimary then
         printDec (1);
      else
         printDec (0);
      end if;
      debugPrint ("" & LF);

      if barPhys = 0 or else dmaPhys = 0 then
         fail ("missing devmgr transport info");
         return;
      end if;

      --  Bank size from the launch configuration's DMA bytes: the bytes of one
      --  bank, or of two equal banks when the second exists.
      declare
         Total : Unsigned_64 := dmaBytes;
      begin
         if secondDmaPhys /= 0 then
            Total := Total / 2;
         end if;
         if Total = Unsigned_64 (LARGE_BANK_BYTES) then
            bankBytes := LARGE_BANK_BYTES;
         elsif Total = Unsigned_64 (SMALL_BANK_BYTES) then
            bankBytes := SMALL_BANK_BYTES;
            --  devmgr gives 32 MiB banks to guests of 1 GiB or more with the
            --  contiguous memory; say what this one allows.
            debugPrint ("virtio-gpu: DMA bank 16 MiB, not 32: three buffers of" &
              Storage_Offset'Image (bufferCapacity) & " bytes (modes up to 1280x1024)" & LF);
         else
            fail ("unexpected DMA bank size");
            return;
         end if;
      end;

      initTransport;
      if driverFailed then
         return;
      end if;

      --  The device configuration (display events) is optional: without it the
      --  outputs keep their startup modes.
      deviceConfigReady := deviceOff /= 0 and then deviceOff mod 4 = 0 and then
        deviceOff <= barBytes and then GPU_CONFIG_BYTES <= barBytes - deviceOff;
      if deviceConfigReady then
         debugPrint ("virtio-gpu: display events enabled" & LF);
      else
         debugPrint ("virtio-gpu: no device configuration; modes fixed" & LF);
      end if;

      initGpu;
      if driverFailed then
         return;
      end if;

      Present := True;
      if messageInterrupts and then Startup.Device.Present then
         IRQ       := Startup.Device.Value;
         IRQ_Count := Positive (interruptBlock.Count);
      end if;
   end Probe_Virtio_GPU;

   procedure Send_Virtio_Readiness (Ready : Boolean) is
   begin
      if Ready then
         debugPrint ("virtio-gpu: ready" & LF);
         CuBit.Foundation.Runtime.Report_Driver_Ready (Startup.Ready, Ready => True);
         initVenus;
      else
         CuBit.Foundation.Runtime.Report_Driver_Ready (Startup.Ready, Ready => False);
      end if;
   end Send_Virtio_Readiness;

   procedure On_Virtio_IRQ
     (Bits : Unsigned_64;
      Done : in out Boolean)
   is
      pragma Unreferenced (Done);
   begin
      if messageInterrupts then
         --  MSI-X needs no acknowledgement in the device. A configuration
         --  change (display event) has its own entry when the device has
         --  two; otherwise any interrupt may be one, and readDisplayEvent
         --  checks events_read once the control queue is idle.
         if interruptBlock.Count < 2 or else
           CuBit.Device_Interrupts.Fired_Bit (Bits, Natural (CONFIG_ENTRY))
         then
            displayEventPending := True;
         end if;
      else
         declare
            --  Reading the ISR acknowledges (clears) it: read it exactly once.
            Status : constant Unsigned_8 :=
              CuBit.Barriers.MMIO_Read8
                (To_Address (Integer_Address (BAR_VIRT_BASE + isrOff)));
         begin
            --  A configuration change (display event) is handled once the
            --  control queue is idle.
            if Status /= 16#FF# and then (Status and ISR_CONFIG_CHANGE) /= 0 then
               debugPrint ("virtio-gpu: configuration change interrupt" & LF);
               displayEventPending := True;
            end if;
         end;
      end if;
   end On_Virtio_IRQ;

   procedure Handle_Virtio_Request
     (From    : Process_ID;
      Request : Message;
      Done    : in out Boolean)
   is
   begin
      handleRequest (From, Request);
      if driverFailed then
         Done := True;
      end if;
   end Handle_Virtio_Request;

   procedure Poll_Virtio_Work
     (Now           : CuBit.Foundation.Milliseconds;
      Did_Work      : out Boolean;
      Sleep_Allowed : out Boolean;
      Done          : in out Boolean)
   is
      use type CuBit.Foundation.Milliseconds;
      Cmd_Progress   : Boolean := False;
      Venus_Progress : Boolean := False;
   begin
      Did_Work := False;
      Sleep_Allowed := True;

      collectCommands (Cmd_Progress);
      if Cmd_Progress then
         Did_Work := True;
      end if;

      if venusRenderCtrlArmed then
         Service_Venus_Render_Control (Venus_Progress);
         if Venus_Progress then
            Did_Work := True;
         end if;
      end if;

      if displayEventPending and then commandsIdle then
         readDisplayEvent;
         Did_Work := True;
      end if;

      if Now /= CuBit.Foundation.Runtime.Wait_Forever_Ms
        and then Unsigned_64 (Now) >= metricsAt
        and then Unsigned_64 (Now) - metricsAt >= 1000
      then
         metricsAt := Unsigned_64 (Now);
         CuBit.Graphics_Metrics_IO.Publish
           (GM.GPU_Upload_Request, uploads, uploadReporter);
         CuBit.Graphics_Metrics_IO.Publish
           (GM.GPU_Legacy_Copy, legacyCopies, legacyReporter);
      end if;

      if driverFailed then
         Done := True;
      end if;
   end Poll_Virtio_Work;

   procedure Before_Virtio_Sleep (Work_Pending : out Boolean) is
   begin
      Work_Pending :=
        used.idx /= lastUsedIdx
        or else (displayEventPending and then commandsIdle);
   end Before_Virtio_Sleep;

   function Virtio_Next_Deadline
     (Now : CuBit.Foundation.Milliseconds) return CuBit.Foundation.Milliseconds
   is
      Deadline : Unsigned_64 :=
        (if metricsAt > Unsigned_64'Last - 1000 then Unsigned_64'Last
         else metricsAt + 1000);
      Now_U64  : constant Unsigned_64 := Unsigned_64 (Now);
      Next_1ms : constant Unsigned_64 :=
        (if Now_U64 < Unsigned_64'Last then Now_U64 + 1 else Unsigned_64'Last);
   begin
      for Item of Pending loop
         if Item.Phase in Transfer | Awaiting_Scanout | Set_Scanout | Flush then
            if not messageInterrupts then
               Deadline := Unsigned_64'Min (Deadline, Next_1ms);
            else
               Deadline := Unsigned_64'Min (Deadline, Item.Deadline);
            end if;
         elsif Item.Phase = Awaiting_Vblank then
            --  The next millisecond: the latch is polled, as intel-gpu does.
            Deadline := Unsigned_64'Min (Deadline, Next_1ms);
         end if;
      end loop;
      if cursorTransfer.Phase = Transfer then
         if not messageInterrupts then
            Deadline := Unsigned_64'Min (Deadline, Next_1ms);
         else
            Deadline := Unsigned_64'Min (Deadline, cursorTransfer.Deadline);
         end if;
      end if;
      --  A cursor queue that was full is retried by polling soon.
      if cursorsPending then
         Deadline := Unsigned_64'Min (Deadline, Next_1ms);
      end if;
      return CuBit.Foundation.Milliseconds (Deadline);
   end Virtio_Next_Deadline;

   procedure Quiesce_Virtio_GPU is
      package MO renames CuBit.Handles.Memory_Objects;
      package MA renames Memory_Object_ABI;
      package N  renames CuBit.Handles.Notifications;
      Ignore_R : MA.Outcome;
      Ignore_B : Boolean;
      pragma Unreferenced (Ignore_R, Ignore_B);
   begin
      if N.Valid (watchWaker) then
         Ignore_B := N.Close (watchWaker);
         watchWaker := N.No_Waker;
      end if;
      for H in Head_Index loop
         if Cursor_Mem (H).Live then
            Ignore_R := MO.Revoke (Cursor_Mem (H).Mem);
            Ignore_B := MO.Close (Cursor_Mem (H).Mem);
            Cursor_Mem (H) := (others => <>);
         end if;
         for B in Buffer_Index loop
            if Lent (H, B).Live then
               Ignore_R := MO.Revoke (Lent (H, B).Mem);
               Ignore_B := MO.Close (Lent (H, B).Mem);
               Lent (H, B) := (others => <>);
            end if;
            if Scanout (H, B).Live then
               Ignore_R := MO.Revoke (Scanout (H, B).Mem);
               Ignore_B := MO.Close (Scanout (H, B).Mem);
               Scanout (H, B) := (others => <>);
            end if;
         end loop;
      end loop;
      for Sess in VV.Session_Slot loop
         if MO.Valid (venusSubmitMem (Sess)) then
            Ignore_R := MO.Revoke (venusSubmitMem (Sess));
            Ignore_B := MO.Close (venusSubmitMem (Sess));
            venusSubmitMem (Sess) := MO.No_Memory;
         end if;
      end loop;
   end Quiesce_Virtio_GPU;

   package Driver is new CuBit.Foundation.GPU_Driver
     (Service_Role              =>
        (if Startup.Registration.Present
         then CuBit.Foundation.Role_ID (DRIVER_GPU)
         else CuBit.Foundation.No_Role),
      Max_Carried_Handles       => 4,
      Route_Console_To_Logstore => True,
      Deliver_Control_Events    => False,
      Max_Requests_Per_Turn     => 8,
      Reply_OK_Label            => 16#F000#,
      Readiness                 => CuBit.Foundation.Lifecycle.Custom_Report,
      Missing_Policy            => CuBit.Foundation.Lifecycle.Exit_On_Missing,
      Configure_Mode            => CuBit.Foundation.Lifecycle.No_Configure_Handshake,
      Probe_And_Init            => Probe_Virtio_GPU,
      Send_Readiness            => Send_Virtio_Readiness,
      On_IRQ                    => On_Virtio_IRQ,
      Handle_Request            => Handle_Virtio_Request,
      Poll_Work                 => Poll_Virtio_Work,
      Before_Sleep              => Before_Virtio_Sleep,
      Next_Deadline             => Virtio_Next_Deadline,
      Quiesce                   => Quiesce_Virtio_GPU);

begin
   Driver.Run
     (Devmgr       => Startup.Ready,
      Registration =>
        (if Startup.Registration.Present then Startup.Registration.Value
         else CuBit.Handles.No_Notification));
end main;
