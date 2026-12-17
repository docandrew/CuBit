------------------------------------------------------------------------------
--  CuBitOS — ARM GICv3 Interrupt Translation Service (ITS) Driver
------------------------------------------------------------------------------
pragma Ada_2022;
with System;
with System.Machine_Code; use System.Machine_Code;
with System.Storage_Elements; use System.Storage_Elements;

with Acpi_Its;
with BuddyAllocator;
with Mem_mgr;
with TextIO; use TextIO;
with Util;
with Virtmem;

package body GICv3_ITS with SPARK_Mode => Off is
   use type System.Address;
   use type BuddyAllocator.Order;

   Linear_Base : constant Unsigned_64 := 16#FFFF_8000_0000_0000#;
   Max_CPUs    : constant := 128;

   --  GICD_TYPER
   GICD_TYPER_Off  : constant Unsigned_64 := 16#0004#;
   GICD_TYPER_LPIS : constant Unsigned_32 := Shift_Left (1, 17);

   --  GICR LPI registers (RD_base)
   GICR_CTLR_Off        : constant Unsigned_64 := 16#0000#;
   GICR_CTLR_EnableLPIs : constant Unsigned_32 := 16#0000_0001#;
   GICR_CTLR_RWP        : constant Unsigned_32 := 16#0000_0008#;
   GICR_TYPER_Off       : constant Unsigned_64 := 16#0008#;
   GICR_TYPER_PLPIS     : constant Unsigned_64 := 16#0000_0001#;
   GICR_PROPBASER_Off   : constant Unsigned_64 := 16#0070#;
   GICR_PENDBASER_Off   : constant Unsigned_64 := 16#0078#;

   --  ITS Control Frame registers
   GITS_CTLR_Off       : constant Unsigned_64 := 16#0000#;
   GITS_CTLR_Enabled   : constant Unsigned_32 := 16#0000_0001#;
   GITS_CTLR_Quiescent : constant Unsigned_32 := 16#8000_0000#;
   GITS_TYPER_Off      : constant Unsigned_64 := 16#0008#;
   GITS_TYPER_Physical : constant Unsigned_64 := 16#0000_0001#;
   GITS_TYPER_PTA      : constant Unsigned_64 := Shift_Left (1, 19);
   GITS_CBASER_Off     : constant Unsigned_64 := 16#0080#;
   GITS_CWRITER_Off    : constant Unsigned_64 := 16#0088#;
   GITS_CREADR_Off     : constant Unsigned_64 := 16#0090#;
   GITS_BASER_Base_Off : constant Unsigned_64 := 16#0100#;
   GITS_TRANSLATER_Off : constant Unsigned_64 := GITS_TRANSLATER_Offset;

   --  ITS Command opcodes
   CMD_SYNC    : constant Unsigned_64 := 16#05#;
   CMD_MAPD    : constant Unsigned_64 := 16#08#;
   CMD_MAPC    : constant Unsigned_64 := 16#09#;
   CMD_MAPTI   : constant Unsigned_64 := 16#0A#;
   CMD_INV     : constant Unsigned_64 := 16#0C#;
   CMD_INVALL  : constant Unsigned_64 := 16#0D#;
   CMD_DISCARD : constant Unsigned_64 := 16#0F#;

   --  Cacheability & Shareability encodings
   BASER_VALID    : constant Unsigned_64 := Shift_Left (1, 63);
   BASER_INDIRECT : constant Unsigned_64 := Shift_Left (1, 62);
   BASER_INNER_WB : constant Unsigned_64 := Shift_Left (7, 59);
   BASER_INNER_NC : constant Unsigned_64 := Shift_Left (1, 59);
   BASER_OUTER_WB : constant Unsigned_64 := Shift_Left (7, 53);
   BASER_IS       : constant Unsigned_64 := Shift_Left (1, 10);
   BASER_SHARE_MASK : constant Unsigned_64 := Shift_Left (3, 10);

   --  GICR_PROPBASER / GICR_PENDBASER attributes
   GICR_INNER_WB : constant Unsigned_64 := Shift_Left (7, 7);
   GICR_INNER_NC : constant Unsigned_64 := Shift_Left (1, 7);
   GICR_OUTER_WB : constant Unsigned_64 := Shift_Left (7, 56);
   GICR_IS       : constant Unsigned_64 := Shift_Left (1, 10);
   GICR_PTZ      : constant Unsigned_64 := Shift_Left (1, 62);

   --  14-bit IntIDs (IDbits = 13 -> 0 .. 16383, LPIs 8192 .. 16383 = 8 KiB)
   LPI_ID_Bits_Target : constant Natural := 13;
   Prop_Table_Order   : constant BuddyAllocator.Order := 1;     --  8 KiB
   Prop_Table_Bytes   : constant Unsigned_64 := 8192;
   Pend_Table_Order   : constant BuddyAllocator.Order := 4;     --  64 KiB (64K aligned)
   Pend_Table_Bytes   : constant Unsigned_64 := 65536;
   Cmd_Queue_Order    : constant BuddyAllocator.Order := 2;     --  16 KiB (512 cmds)
   Cmd_Queue_Pages    : constant Unsigned_64 := 4;
   Cmd_Queue_Bytes    : constant Unsigned_64 := 16384;

   --  LPI configuration byte: RES1 (bit 1), Priority 0x80
   LPI_Prop_Disabled : constant Unsigned_8 := 16#82#;
   LPI_Prop_Enabled  : constant Unsigned_8 := 16#83#;

   Max_Mapped_Devices : constant := 64;

   type ITS_Unit is record
      Active           : Boolean     := False;
      ITS_ID           : Unsigned_32 := 0;
      Phys_Base        : Unsigned_64 := 0;
      Virt_Base        : Unsigned_64 := 0;
      PTA              : Boolean     := True;
      ITT_Entry_Bytes  : Natural     := 8;
      EventID_Bits     : Natural     := 16;
      DeviceID_Bits    : Natural     := 16;
      Cmd_Virt         : System.Address := System.Null_Address;
      Cmd_Phys         : Unsigned_64 := 0;
      Cmd_Write_Off    : Unsigned_64 := 0;
      Dev_Indirect     : Boolean     := False;
      Dev_L1_Virt      : System.Address := System.Null_Address;
      Dev_L1_Phys      : Unsigned_64 := 0;
      Dev_Page_Bytes   : Unsigned_64 := 4096;
      Dev_Page_Order   : BuddyAllocator.Order := 0;
      Dev_Entry_Bytes  : Natural     := 8;
      Dev_L1_Entries   : Unsigned_64 := 0;
      Dev_L2_Entries   : Unsigned_64 := 0;
      Dev_Max_IDs      : Unsigned_64 := 0;
   end record;

   ITS_Enabled     : Boolean := False with Atomic;
   LPI_ID_Bits     : Natural := LPI_ID_Bits_Target;
   Prop_Virt       : System.Address := System.Null_Address;
   Prop_Phys       : Unsigned_64 := 0;

   Units           : array (0 .. Acpi_Its.Max_ITS_Controllers - 1) of ITS_Unit := [others => <>];
   Unit_Count      : Natural := 0;

   CPU_Pend_Virt   : array (0 .. Max_CPUs - 1) of System.Address := [others => System.Null_Address];
   CPU_RD_Virt     : array (0 .. Max_CPUs - 1) of Unsigned_64 := [others => 0];
   CPU_Proc_Num    : array (0 .. Max_CPUs - 1) of Unsigned_16 := [others => 0];

   Mapped_Devices  : Mapped_Dev_Array := [others => <>];
   Vector_Bindings : Vector_Bind_Array := [others => <>];

   ITS_Spinlock   : aliased Unsigned_32 := 0 with Atomic;

   procedure Clean_DCache_PoC (Addr : System.Address; Len : Unsigned_64)
     with Import, Convention => C, External_Name => "aarch64_clean_dcache_poc";

   function Read32 (Addr : Unsigned_64) return Unsigned_32 with Inline is
      Val : Unsigned_32;
   begin
      Asm ("ldr %w0, [%1]",
           Outputs  => Unsigned_32'Asm_Output ("=r", Val),
           Inputs   => Unsigned_64'Asm_Input ("r", Addr),
           Clobber  => "memory",
           Volatile => True);
      return Val;
   end Read32;

   procedure Write32 (Addr : Unsigned_64; Value : Unsigned_32) with Inline is
   begin
      Asm ("str %w0, [%1]",
           Inputs   => [Unsigned_32'Asm_Input ("r", Value),
                        Unsigned_64'Asm_Input ("r", Addr)],
           Clobber  => "memory",
           Volatile => True);
   end Write32;

   function Read64 (Addr : Unsigned_64) return Unsigned_64 with Inline is
      Val : Unsigned_64;
   begin
      Asm ("ldr %0, [%1]",
           Outputs  => Unsigned_64'Asm_Output ("=r", Val),
           Inputs   => Unsigned_64'Asm_Input ("r", Addr),
           Clobber  => "memory",
           Volatile => True);
      return Val;
   end Read64;

   procedure Write64 (Addr : Unsigned_64; Value : Unsigned_64) with Inline is
   begin
      Asm ("str %0, [%1]",
           Inputs   => [Unsigned_64'Asm_Input ("r", Value),
                        Unsigned_64'Asm_Input ("r", Addr)],
           Clobber  => "memory",
           Volatile => True);
   end Write64;

   procedure Acquire_ITS_Lock (Saved_DAIF : out Unsigned_64) is
      Lock_Addr : constant System.Address := ITS_Spinlock'Address;
   begin
      Asm ("mrs %0, daif"          & ASCII.LF & ASCII.HT &
           "msr daifset, #2"       & ASCII.LF & ASCII.HT &
           "1: ldaxr w9, [%1]"     & ASCII.LF & ASCII.HT &
           "cbnz w9, 2f"           & ASCII.LF & ASCII.HT &
           "mov w10, #1"           & ASCII.LF & ASCII.HT &
           "stlxr w11, w10, [%1]"  & ASCII.LF & ASCII.HT &
           "cbnz w11, 2f"          & ASCII.LF & ASCII.HT &
           "b 3f"                  & ASCII.LF & ASCII.HT &
           "2: yield"              & ASCII.LF & ASCII.HT &
           "b 1b"                  & ASCII.LF & ASCII.HT &
           "3:",
           Outputs  => Unsigned_64'Asm_Output ("=&r", Saved_DAIF),
           Inputs   => System.Address'Asm_Input ("r", Lock_Addr),
           Clobber  => "x9, x10, x11, cc, memory",
           Volatile => True);
   end Acquire_ITS_Lock;

   procedure Release_ITS_Lock (Saved_DAIF : Unsigned_64) is
      Lock_Addr : constant System.Address := ITS_Spinlock'Address;
   begin
      Asm ("stlr wzr, [%0]" & ASCII.LF & ASCII.HT &
           "msr daif, %1",
           Inputs   => [System.Address'Asm_Input ("r", Lock_Addr),
                        Unsigned_64'Asm_Input ("r", Saved_DAIF)],
           Clobber  => "memory",
           Volatile => True);
   end Release_ITS_Lock;

   procedure Wait_GICR_RWP (RD_Virt : Unsigned_64) is
      Spins : Natural := 0;
   begin
      while (Read32 (RD_Virt + GICR_CTLR_Off) and GICR_CTLR_RWP) /= 0 loop
         Spins := Spins + 1;
         exit when Spins >= 1_000_000;
      end loop;
   end Wait_GICR_RWP;

   function RD_Target_Word (U : ITS_Unit; CPU : Natural) return Unsigned_64 is
   begin
      if U.PTA then
         return (CPU_RD_Virt (CPU) - Linear_Base) and 16#000F_FFFF_FFFF_0000#;
      else
         return Shift_Left (Unsigned_64 (CPU_Proc_Num (CPU)), 16);
      end if;
   end RD_Target_Word;

   procedure Wait_Queue_Drain (U : in out ITS_Unit) is
      Spins : Natural := 0;
      Creadr : Unsigned_64;
   begin
      loop
         Creadr := Read64 (U.Virt_Base + GITS_CREADR_Off);
         exit when (Creadr and 16#000F_FFE0#) = U.Cmd_Write_Off;
         exit when (Creadr and 1) /= 0;  --  Stalled
         Spins := Spins + 1;
         exit when Spins >= 5_000_000;
         Asm ("yield", Volatile => True);
      end loop;
   end Wait_Queue_Drain;

   procedure Submit_Command
     (U   : in out ITS_Unit;
      DW0 : Unsigned_64;
      DW1 : Unsigned_64;
      DW2 : Unsigned_64;
      DW3 : Unsigned_64)
   is
      Next_Off : constant Unsigned_64 := (U.Cmd_Write_Off + 32) mod Cmd_Queue_Bytes;
      Slot_Addr : constant System.Address :=
        U.Cmd_Virt + Storage_Offset (U.Cmd_Write_Off);
      Spins : Natural := 0;
      type Cmd_Words is array (0 .. 3) of Unsigned_64;
      Cmd : Cmd_Words with Import, Volatile, Address => Slot_Addr;
   begin
      --  Ensure the ring slot is not still unread by the ITS.
      while (Read64 (U.Virt_Base + GITS_CREADR_Off) and 16#000F_FFE0#) = Next_Off loop
         Spins := Spins + 1;
         exit when Spins >= 2_000_000;
         Asm ("yield", Volatile => True);
      end loop;

      Cmd (0) := DW0;
      Cmd (1) := DW1;
      Cmd (2) := DW2;
      Cmd (3) := DW3;
      Clean_DCache_PoC (Slot_Addr, 32);
      Asm ("dsb sy", Clobber => "memory", Volatile => True);

      U.Cmd_Write_Off := Next_Off;
      Write64 (U.Virt_Base + GITS_CWRITER_Off, Next_Off);
   end Submit_Command;

   procedure Issue_MAPC (U : in out ITS_Unit; CPU : Natural) is
      DW2 : constant Unsigned_64 :=
        BASER_VALID or RD_Target_Word (U, CPU) or (Unsigned_64 (CPU) and 16#FFFF#);
   begin
      Submit_Command (U, CMD_MAPC, 0, DW2, 0);
   end Issue_MAPC;

   procedure Issue_INVALL (U : in out ITS_Unit; CPU : Natural) is
   begin
      Submit_Command (U, CMD_INVALL, 0, Unsigned_64 (CPU) and 16#FFFF#, 0);
   end Issue_INVALL;

   procedure Issue_SYNC (U : in out ITS_Unit; CPU : Natural) is
   begin
      Submit_Command (U, CMD_SYNC, 0, RD_Target_Word (U, CPU), 0);
      Wait_Queue_Drain (U);
   end Issue_SYNC;

   procedure Issue_MAPD
     (U          : in out ITS_Unit;
      Device_ID  : Unsigned_32;
      ITT_Phys   : Unsigned_64;
      Event_Bits : Natural;
      Valid      : Boolean)
   is
      DW0 : constant Unsigned_64 :=
        CMD_MAPD or Shift_Left (Unsigned_64 (Device_ID), 32);
      DW1 : constant Unsigned_64 :=
        Unsigned_64 (Event_Bits - 1) and 16#1F#;
      DW2 : constant Unsigned_64 :=
        (if Valid then BASER_VALID or (ITT_Phys and 16#000F_FFFF_FFFF_FF00#) else 0);
   begin
      Submit_Command (U, DW0, DW1, DW2, 0);
   end Issue_MAPD;

   procedure Issue_MAPTI
     (U         : in out ITS_Unit;
      Device_ID : Unsigned_32;
      Event_ID  : Unsigned_32;
      Int_ID    : Unsigned_32;
      CPU       : Natural)
   is
      DW0 : constant Unsigned_64 :=
        CMD_MAPTI or Shift_Left (Unsigned_64 (Device_ID), 32);
      DW1 : constant Unsigned_64 :=
        Unsigned_64 (Event_ID) or Shift_Left (Unsigned_64 (Int_ID), 32);
      DW2 : constant Unsigned_64 :=
        Unsigned_64 (CPU) and 16#FFFF#;
   begin
      Submit_Command (U, DW0, DW1, DW2, 0);
   end Issue_MAPTI;

   procedure Issue_INV
     (U         : in out ITS_Unit;
      Device_ID : Unsigned_32;
      Event_ID  : Unsigned_32)
   is
   begin
      Submit_Command
        (U,
         CMD_INV or Shift_Left (Unsigned_64 (Device_ID), 32),
         Unsigned_64 (Event_ID),
         0, 0);
   end Issue_INV;

   procedure Issue_DISCARD
     (U         : in out ITS_Unit;
      Device_ID : Unsigned_32;
      Event_ID  : Unsigned_32)
   is
   begin
      Submit_Command
        (U,
         CMD_DISCARD or Shift_Left (Unsigned_64 (Device_ID), 32),
         Unsigned_64 (Event_ID),
         0, 0);
   end Issue_DISCARD;

   procedure Probe_BASER_Page_Size
     (Reg_Addr   : Unsigned_64;
      Page_Field : out Unsigned_64;
      Page_Bytes : out Unsigned_64;
      Page_Order : out BuddyAllocator.Order)
   is
      Val : Unsigned_64 := Read64 (Reg_Addr);
      Sel : Unsigned_64;
   begin
      --  Request 4 KiB pages first with Valid=0; read back supported encoding.
      Val := Val and (not BASER_VALID) and (not Shift_Left (Unsigned_64'(3), 8));
      Write64 (Reg_Addr, Val);
      Sel := Shift_Right (Read64 (Reg_Addr), 8) and 3;
      case Sel is
         when 0 =>
            Page_Field := 0;
            Page_Bytes := 4096;
            Page_Order := 0;
         when 1 =>
            Page_Field := Shift_Left (1, 8);
            Page_Bytes := 16384;
            Page_Order := 2;
         when others =>
            Page_Field := Shift_Left (2, 8);
            Page_Bytes := 65536;
            Page_Order := 4;
      end case;
   end Probe_BASER_Page_Size;

   procedure Write_BASER_With_Cache_Fallback
     (Reg_Addr : Unsigned_64;
      Template : Unsigned_64)
   is
      Val : Unsigned_64;
   begin
      Write64 (Reg_Addr, Template or BASER_IS or BASER_INNER_WB or BASER_OUTER_WB);
      Val := Read64 (Reg_Addr);
      if (Val and BASER_SHARE_MASK) = 0 then
         Write64 (Reg_Addr, Template or BASER_INNER_NC);
      end if;
   end Write_BASER_With_Cache_Fallback;

   function Setup_One_ITS
     (Idx       : Natural;
      ITS_ID    : Unsigned_32;
      Phys_Base : Unsigned_64) return Boolean
   is
      U        : ITS_Unit;
      Ctlr     : Unsigned_32;
      Typer    : Unsigned_64;
      Spins    : Natural := 0;
      Ignore   : System.Address;
      pragma Unreferenced (Ignore);
      Have_Dev : Boolean := False;
      Have_Col : Boolean := False;
      function Map_IO_Frame is new Mem_mgr.mapIOFrame (BuddyAllocator.allocFrame);
   begin
      if Phys_Base >= 16#4000_0000# - (Acpi_Its.ITS_MMIO_Bytes - 1) then
         for P in 0 .. Natural (Acpi_Its.ITS_MMIO_Bytes / 4096) - 1 loop
            if not Map_IO_Frame
              (Virtmem.PhysAddress (Phys_Base + Unsigned_64 (P) * 4096),
               Virtmem.PG_IO)
            then
               return False;
            end if;
         end loop;
      end if;

      U.ITS_ID    := ITS_ID;
      U.Phys_Base := Phys_Base;
      U.Virt_Base := Linear_Base + Phys_Base;

      --  1. Ensure ITS is disabled and quiescent before touching CBASER/BASER.
      Ctlr := Read32 (U.Virt_Base + GITS_CTLR_Off);
      if (Ctlr and GITS_CTLR_Enabled) /= 0 then
         Write32 (U.Virt_Base + GITS_CTLR_Off, Ctlr and (not GITS_CTLR_Enabled));
      end if;
      while (Read32 (U.Virt_Base + GITS_CTLR_Off) and GITS_CTLR_Quiescent) = 0 loop
         Spins := Spins + 1;
         exit when Spins >= 1_000_000;
      end loop;

      Typer := Read64 (U.Virt_Base + GITS_TYPER_Off);
      if (Typer and GITS_TYPER_Physical) = 0 then
         println ("GICv3-ITS: TYPER.Physical=0");
         return False;
      end if;

      U.PTA             := (Typer and GITS_TYPER_PTA) /= 0;
      U.ITT_Entry_Bytes := Natural ((Shift_Right (Typer, 4) and 16#F#) + 1);
      U.EventID_Bits    := Natural ((Shift_Right (Typer, 8) and 16#1F#) + 1);
      U.DeviceID_Bits   := Natural ((Shift_Right (Typer, 13) and 16#1F#) + 1);

      --  2. Allocate 16 KiB command queue and configure GITS_CBASER.
      BuddyAllocator.alloc (Cmd_Queue_Order, U.Cmd_Virt);
      if U.Cmd_Virt = BuddyAllocator.NO_BLOCK_AVAILABLE then
         return False;
      end if;
      Ignore := Util.memset (U.Cmd_Virt, 0, Storage_Count (Cmd_Queue_Bytes));
      Clean_DCache_PoC (U.Cmd_Virt, Cmd_Queue_Bytes);
      U.Cmd_Phys := Unsigned_64 (Virtmem.V2P (U.Cmd_Virt));
      U.Cmd_Write_Off := 0;

      declare
         CB_Tmpl : constant Unsigned_64 :=
           BASER_VALID
           or (U.Cmd_Phys and 16#000F_FFFF_FFFF_F000#)
           or (Cmd_Queue_Pages - 1);
      begin
         Write_BASER_With_Cache_Fallback (U.Virt_Base + GITS_CBASER_Off, CB_Tmpl);
      end;
      Write64 (U.Virt_Base + GITS_CWRITER_Off, 0);

      --  3. Configure GITS_BASER[0..7] Device (Type 1) and Collection (Type 3) tables.
      for I in 0 .. 7 loop
         declare
            Reg_Addr   : constant Unsigned_64 := U.Virt_Base + GITS_BASER_Base_Off + Unsigned_64 (I) * 8;
            Orig       : constant Unsigned_64 := Read64 (Reg_Addr);
            Tbl_Type   : constant Unsigned_64 := Shift_Right (Orig, 56) and 7;
            Entry_Sz   : constant Natural := Natural ((Shift_Right (Orig, 48) and 16#1F#) + 1);
            Page_Field : Unsigned_64;
            Page_Bytes : Unsigned_64;
            Page_Order : BuddyAllocator.Order;
         begin
            if Tbl_Type = 1 and then not Have_Dev then
               Probe_BASER_Page_Size (Reg_Addr, Page_Field, Page_Bytes, Page_Order);
               U.Dev_Page_Bytes := Page_Bytes;
               U.Dev_Page_Order := Page_Order;
               U.Dev_Entry_Bytes := Entry_Sz;

               --  Try 2-level Indirect first (1 L1 page covers (Page_Bytes/8)*(Page_Bytes/Entry_Sz) IDs).
               declare
                  L1_Virt : System.Address;
                  L1_Phys : Unsigned_64;
                  Tmpl    : Unsigned_64;
                  RB      : Unsigned_64;
               begin
                  BuddyAllocator.alloc (Page_Order, L1_Virt);
                  if L1_Virt = BuddyAllocator.NO_BLOCK_AVAILABLE then
                     return False;
                  end if;
                  Ignore := Util.memset (L1_Virt, 0, Storage_Count (Page_Bytes));
                  Clean_DCache_PoC (L1_Virt, Page_Bytes);
                  L1_Phys := Unsigned_64 (Virtmem.V2P (L1_Virt));

                  Tmpl := BASER_VALID or BASER_INDIRECT or Page_Field
                    or (L1_Phys and 16#0000_FFFF_FFFF_F000#);
                  Write_BASER_With_Cache_Fallback (Reg_Addr, Tmpl);
                  RB := Read64 (Reg_Addr);

                  if (RB and BASER_INDIRECT) /= 0 then
                     U.Dev_Indirect   := True;
                     U.Dev_L1_Virt    := L1_Virt;
                     U.Dev_L1_Phys    := L1_Phys;
                     U.Dev_L1_Entries := Page_Bytes / 8;
                     U.Dev_L2_Entries := Page_Bytes / Unsigned_64 (Entry_Sz);
                     U.Dev_Max_IDs    := U.Dev_L1_Entries * U.Dev_L2_Entries;
                     Have_Dev         := True;
                  else
                     --  Hardware does not support Indirect: fall back to flat table.
                     BuddyAllocator.free (Page_Order, L1_Virt);
                     declare
                        Target_IDs : constant Unsigned_64 :=
                          Shift_Left (1, Natural'Min (U.DeviceID_Bits, 16));
                        Need_Bytes : constant Unsigned_64 :=
                          Target_IDs * Unsigned_64 (Entry_Sz);
                        Pages_Need : Unsigned_64 :=
                          (Need_Bytes + Page_Bytes - 1) / Page_Bytes;
                        Flat_Order : BuddyAllocator.Order := Page_Order;
                        Block_Bytes : Unsigned_64 := Page_Bytes;
                        Flat_Virt  : System.Address;
                        Flat_Phys  : Unsigned_64;
                     begin
                        if Pages_Need > 256 then
                           Pages_Need := 256;
                        end if;
                        while Block_Bytes < Pages_Need * Page_Bytes
                          and then Flat_Order < BuddyAllocator.Order'Last
                        loop
                           Flat_Order := Flat_Order + 1;
                           Block_Bytes := Block_Bytes * 2;
                        end loop;
                        Pages_Need := Unsigned_64'Min (256, Block_Bytes / Page_Bytes);

                        BuddyAllocator.alloc (Flat_Order, Flat_Virt);
                        if Flat_Virt = BuddyAllocator.NO_BLOCK_AVAILABLE then
                           return False;
                        end if;
                        Ignore := Util.memset (Flat_Virt, 0, Storage_Count (Block_Bytes));
                        Clean_DCache_PoC (Flat_Virt, Block_Bytes);
                        Flat_Phys := Unsigned_64 (Virtmem.V2P (Flat_Virt));

                        Tmpl := BASER_VALID or Page_Field
                          or (Flat_Phys and 16#0000_FFFF_FFFF_F000#)
                          or (Pages_Need - 1);
                        Write_BASER_With_Cache_Fallback (Reg_Addr, Tmpl);
                        U.Dev_Indirect := False;
                        U.Dev_Max_IDs  := (Pages_Need * Page_Bytes) / Unsigned_64 (Entry_Sz);
                        Have_Dev     := True;
                     end;
                  end if;
               end;

            elsif Tbl_Type = 4 and then not Have_Col then
               --  GITS_BASER Type 4 = Interrupt Collections (ARM GICv3 spec).
               Probe_BASER_Page_Size (Reg_Addr, Page_Field, Page_Bytes, Page_Order);
               declare
                  Col_Virt : System.Address;
                  Col_Phys : Unsigned_64;
                  Tmpl     : Unsigned_64;
               begin
                  BuddyAllocator.alloc (Page_Order, Col_Virt);
                  if Col_Virt = BuddyAllocator.NO_BLOCK_AVAILABLE then
                     return False;
                  end if;
                  Ignore := Util.memset (Col_Virt, 0, Storage_Count (Page_Bytes));
                  Clean_DCache_PoC (Col_Virt, Page_Bytes);
                  Col_Phys := Unsigned_64 (Virtmem.V2P (Col_Virt));

                  Tmpl := BASER_VALID or Page_Field
                    or (Col_Phys and 16#0000_FFFF_FFFF_F000#);
                  Write_BASER_With_Cache_Fallback (Reg_Addr, Tmpl);
                  Have_Col := True;
               end;
            end if;
         end;
      end loop;

      if not Have_Dev or else not Have_Col then
         print ("GICv3-ITS: missing BASER dev=");
         print (Natural'(if Have_Dev then 1 else 0));
         print (" col=");
         print (Natural'(if Have_Col then 1 else 0));
         print (" typer=");
         println (Typer);
         for I in 0 .. 7 loop
            print ("  BASER[");
            print (I);
            print ("]=");
            println (Read64 (U.Virt_Base + GITS_BASER_Base_Off + Unsigned_64 (I) * 8));
         end loop;
         return False;
      end if;

      --  4. Enable the ITS controller.
      Ctlr := Read32 (U.Virt_Base + GITS_CTLR_Off);
      Write32 (U.Virt_Base + GITS_CTLR_Off, Ctlr or GITS_CTLR_Enabled);
      Asm ("dsb sy" & ASCII.LF & ASCII.HT & "isb",
           Clobber => "memory", Volatile => True);

      U.Active := True;
      Units (Idx) := U;
      return True;
   end Setup_One_ITS;

   procedure Initialize (GICD_Virt : Unsigned_64) is
      Typer       : constant Unsigned_32 := Read32 (GICD_Virt + GICD_TYPER_Off);
      GICD_IDbits : constant Natural := Natural (Shift_Right (Typer, 19) and 16#1F#);
      Ignore      : System.Address;
      pragma Unreferenced (Ignore);
      Any_Active  : Boolean := False;
   begin
      ITS_Enabled := False;
      Unit_Count := 0;
      Units := [others => <>];
      Mapped_Devices := [others => <>];
      Vector_Bindings := [others => <>];

      if not Acpi_Its.Present then
         return;
      end if;

      if (Typer and GICD_TYPER_LPIS) = 0 or else GICD_IDbits < LPI_ID_Bits_Target then
         println ("GICv3-ITS: GICD does not support LPIs; falling back");
         return;
      end if;

      LPI_ID_Bits := Natural'Min (GICD_IDbits, LPI_ID_Bits_Target);

      --  Allocate shared 4 KiB-aligned LPI Configuration Table (GICR_PROPBASER).
      BuddyAllocator.alloc (Prop_Table_Order, Prop_Virt);
      if Prop_Virt = BuddyAllocator.NO_BLOCK_AVAILABLE then
         println ("GICv3-ITS: failed to allocate GICR_PROPBASER table");
         return;
      end if;
      Ignore := Util.memset (Prop_Virt, Storage_Element (LPI_Prop_Disabled),
                             Storage_Count (Prop_Table_Bytes));
      Clean_DCache_PoC (Prop_Virt, Prop_Table_Bytes);
      Prop_Phys := Unsigned_64 (Virtmem.V2P (Prop_Virt));

      Unit_Count := Acpi_Its.ITS_Count;
      for I in 0 .. Unit_Count - 1 loop
         if Setup_One_ITS (I, Acpi_Its.ITS_ID (I), Acpi_Its.ITS_Phys_Base (I)) then
            Any_Active := True;
         end if;
      end loop;

      if Any_Active then
         ITS_Enabled := True;
         print ("GICv3-ITS: enabled LPIs=");
         print (Natural (First_LPI));
         print ("..");
         println (Natural (Unsigned_64 (First_LPI) + Prop_Table_Bytes - 1));
      else
         println ("GICv3-ITS: controller init failed");
      end if;
   end Initialize;

   procedure Init_CPU (CPU : Natural; RD_Virt : Unsigned_64) is
      Typer      : Unsigned_64;
      Ctlr       : Unsigned_32;
      Pend_Virt  : System.Address;
      Pend_Phys  : Unsigned_64;
      Saved_DAIF : Unsigned_64;
      Ignore     : System.Address;
      pragma Unreferenced (Ignore);
   begin
      if not ITS_Enabled or else CPU >= Max_CPUs then
         return;
      end if;

      Typer := Read64 (RD_Virt + GICR_TYPER_Off);
      if (Typer and GICR_TYPER_PLPIS) = 0 then
         return;
      end if;

      CPU_RD_Virt (CPU)  := RD_Virt;
      CPU_Proc_Num (CPU) := Unsigned_16 (Shift_Right (Typer, 8) and 16#FFFF#);

      Ctlr := Read32 (RD_Virt + GICR_CTLR_Off);
      if (Ctlr and GICR_CTLR_EnableLPIs) = 0 then
         if CPU_Pend_Virt (CPU) = System.Null_Address then
            BuddyAllocator.alloc (Pend_Table_Order, Pend_Virt);
            if Pend_Virt = BuddyAllocator.NO_BLOCK_AVAILABLE then
               println ("GICv3-ITS: failed to allocate GICR_PENDBASER");
               return;
            end if;
            Ignore := Util.memset (Pend_Virt, 0, Storage_Count (Pend_Table_Bytes));
            Clean_DCache_PoC (Pend_Virt, Pend_Table_Bytes);
            CPU_Pend_Virt (CPU) := Pend_Virt;
         end if;

         Pend_Phys := Unsigned_64 (Virtmem.V2P (CPU_Pend_Virt (CPU)));

         declare
            Prop_Tmpl : constant Unsigned_64 :=
              (Prop_Phys and 16#000F_FFFF_FFFF_F000#)
              or Unsigned_64 (LPI_ID_Bits);
            Pend_Tmpl : constant Unsigned_64 :=
              GICR_PTZ
              or (Pend_Phys and 16#000F_FFFF_FFFF_0000#);
         begin
            Write64
              (RD_Virt + GICR_PROPBASER_Off,
               Prop_Tmpl or GICR_IS or GICR_INNER_WB or GICR_OUTER_WB);
            if (Read64 (RD_Virt + GICR_PROPBASER_Off) and BASER_SHARE_MASK) = 0 then
               Write64 (RD_Virt + GICR_PROPBASER_Off, Prop_Tmpl or GICR_INNER_NC);
            end if;

            Write64
              (RD_Virt + GICR_PENDBASER_Off,
               Pend_Tmpl or GICR_IS or GICR_INNER_WB or GICR_OUTER_WB);
            if (Read64 (RD_Virt + GICR_PENDBASER_Off) and BASER_SHARE_MASK) = 0 then
               Write64 (RD_Virt + GICR_PENDBASER_Off, Pend_Tmpl or GICR_INNER_NC);
            end if;
         end;

         Write32 (RD_Virt + GICR_CTLR_Off, Ctlr or GICR_CTLR_EnableLPIs);
         Wait_GICR_RWP (RD_Virt);
      end if;

      Acquire_ITS_Lock (Saved_DAIF);
      for I in 0 .. Unit_Count - 1 loop
         if Units (I).Active then
            Issue_MAPC (Units (I), CPU);
            Issue_INVALL (Units (I), CPU);
            Issue_SYNC (Units (I), CPU);
         end if;
      end loop;
      Release_ITS_Lock (Saved_DAIF);
   end Init_CPU;

   function Is_Enabled return Boolean is (ITS_Enabled);

   procedure LPI_To_Device_Vector
     (IntID : Unsigned_32;
      Vec   : out Device_Vector_ABI.Device_Vector;
      Valid : out Boolean)
   is
      Offset : Unsigned_32;
   begin
      Vec := Device_Vector_ABI.First_Vector;
      Valid := False;
      if not ITS_Enabled or else IntID < First_LPI then
         return;
      end if;
      Offset := IntID - First_LPI;
      if Offset < Unsigned_32 (Device_Vector_ABI.Vector_Count) then
         Vec := Device_Vector_ABI.Device_Vector
           (Device_Vector_ABI.First_Vector + Natural (Offset));
         Valid := Vector_Bindings (Vec).Active;
      end if;
   end LPI_To_Device_Vector;

   function Ensure_Indirect_Device_Entry
     (U         : in out ITS_Unit;
      Device_ID : Unsigned_32) return Boolean
   is
      L1_Idx : Unsigned_64;
      Ignore : System.Address;
      pragma Unreferenced (Ignore);
   begin
      if Unsigned_64 (Device_ID) >= U.Dev_Max_IDs then
         return False;
      end if;
      if not U.Dev_Indirect then
         return True;
      end if;
      L1_Idx := Unsigned_64 (Device_ID) / U.Dev_L2_Entries;
      if L1_Idx >= U.Dev_L1_Entries then
         return False;
      end if;
      declare
         type L1_Array is array (0 .. 65535) of Unsigned_64;
         L1 : L1_Array with Import, Volatile, Address => U.Dev_L1_Virt;
      begin
         if (L1 (Natural (L1_Idx)) and BASER_VALID) = 0 then
            declare
               L2_Virt : System.Address;
               L2_Phys : Unsigned_64;
            begin
               BuddyAllocator.alloc (U.Dev_Page_Order, L2_Virt);
               if L2_Virt = BuddyAllocator.NO_BLOCK_AVAILABLE then
                  return False;
               end if;
               Ignore := Util.memset (L2_Virt, 0, Storage_Count (U.Dev_Page_Bytes));
               Clean_DCache_PoC (L2_Virt, U.Dev_Page_Bytes);
               L2_Phys := Unsigned_64 (Virtmem.V2P (L2_Virt));
               L1 (Natural (L1_Idx)) := BASER_VALID or (L2_Phys and 16#000F_FFFF_FFFF_F000#);
               Clean_DCache_PoC (L1 (Natural (L1_Idx))'Address, 8);
               Asm ("dsb sy", Clobber => "memory", Volatile => True);
            end;
         end if;
      end;
      return True;
   end Ensure_Indirect_Device_Entry;

   procedure Set_LPI_Enable (LPI : Unsigned_32; Enable : Boolean) is
      Idx : constant Unsigned_64 := Unsigned_64 (LPI - First_LPI);
      Byte_Addr : constant System.Address := Prop_Virt + Storage_Offset (Idx);
      B : Unsigned_8 with Import, Volatile, Address => Byte_Addr;
   begin
      B := (if Enable then LPI_Prop_Enabled else LPI_Prop_Disabled);
      Clean_DCache_PoC (Byte_Addr, 1);
      Asm ("dsb sy", Clobber => "memory", Volatile => True);
   end Set_LPI_Enable;

   procedure Bind_Device_Vectors
     (Head          : Device_Vector_ABI.Device_Vector;
      Count         : Device_Vector_ABI.Block_Size;
      Requester_ID  : Unsigned_16;
      Target_CPU    : Natural;
      Doorbell_Phys : out Unsigned_64;
      Event_Base    : out Unsigned_32;
      Success       : out Boolean)
   is
      Out_ITS_ID  : Unsigned_32 := 0;
      Device_ID   : Unsigned_32 := 0;
      Mapped      : Boolean := False;
      ITS_Idx     : Integer := -1;
      Saved_DAIF  : Unsigned_64;
      Dev_Slot    : Natural := 0;
      Free_Slot   : Natural := 0;
      Need_MAPD   : Boolean := False;
      Event_Bits  : Natural;
      ITT_Virt    : System.Address;
      ITT_Phys    : Unsigned_64;
      Ignore      : System.Address;
      pragma Unreferenced (Ignore);
   begin
      Doorbell_Phys := 0;
      Event_Base := 0;
      Success := False;

      if not ITS_Enabled or else Target_CPU >= Max_CPUs
        or else CPU_RD_Virt (Target_CPU) = 0
      then
         return;
      end if;

      Acpi_Its.Map_PCI_Requester
        (Segment       => 0,
         Requester_ID  => Requester_ID,
         Out_ITS_ID    => Out_ITS_ID,
         Out_Device_ID => Device_ID,
         Mapped        => Mapped);
      if not Mapped then
         return;
      end if;

      ITS_Idx := Acpi_Its.Find_ITS_Index (Out_ITS_ID);
      if ITS_Idx < 0 or else ITS_Idx >= Unit_Count
        or else not Units (ITS_Idx).Active
      then
         return;
      end if;

      Acquire_ITS_Lock (Saved_DAIF);

      if not Ensure_Indirect_Device_Entry (Units (ITS_Idx), Device_ID) then
         Release_ITS_Lock (Saved_DAIF);
         return;
      end if;

      for I in Mapped_Devices'Range loop
         if Mapped_Devices (I).Valid then
            if Mapped_Devices (I).ITS_Idx = ITS_Idx
              and then Mapped_Devices (I).Device_ID = Device_ID
            then
               Dev_Slot := I;
               exit;
            end if;
         elsif Free_Slot = 0 then
            Free_Slot := I;
         end if;
      end loop;

      if Dev_Slot = 0 then
         if Free_Slot = 0 then
            Release_ITS_Lock (Saved_DAIF);
            return;
         end if;
         Event_Bits := Natural'Min (Units (ITS_Idx).EventID_Bits, 6);
         if 2 ** Event_Bits < Count then
            Release_ITS_Lock (Saved_DAIF);
            return;
         end if;
         BuddyAllocator.alloc (0, ITT_Virt);
         if ITT_Virt = BuddyAllocator.NO_BLOCK_AVAILABLE then
            Release_ITS_Lock (Saved_DAIF);
            return;
         end if;
         Ignore := Util.memset (ITT_Virt, 0, Storage_Count (Virtmem.PAGE_SIZE));
         Clean_DCache_PoC (ITT_Virt, Unsigned_64 (Virtmem.PAGE_SIZE));
         ITT_Phys := Unsigned_64 (Virtmem.V2P (ITT_Virt));
         Dev_Slot := Free_Slot;
         Mapped_Devices (Dev_Slot) :=
           (Valid      => True,
            ITS_Idx    => ITS_Idx,
            Device_ID  => Device_ID,
            ITT_Phys   => ITT_Phys,
            Event_Bits => Event_Bits);
         Need_MAPD := True;
      end if;

      if Need_MAPD then
         Issue_MAPD
           (Units (ITS_Idx),
            Device_ID,
            Mapped_Devices (Dev_Slot).ITT_Phys,
            Mapped_Devices (Dev_Slot).Event_Bits,
            Valid => True);
      end if;

      for Offset in 0 .. Count - 1 loop
         declare
            Vec      : constant Device_Vector_ABI.Device_Vector := Head + Offset;
            LPI      : constant Unsigned_32 :=
              First_LPI + Unsigned_32 (Vec - Device_Vector_ABI.First_Vector);
            Event_ID : constant Unsigned_32 := Unsigned_32 (Offset);
         begin
            Set_LPI_Enable (LPI, Enable => True);
            Issue_MAPTI (Units (ITS_Idx), Device_ID, Event_ID, LPI, Target_CPU);
            Issue_INV (Units (ITS_Idx), Device_ID, Event_ID);
            Vector_Bindings (Vec) :=
              (Active    => True,
               ITS_Idx   => ITS_Idx,
               Device_ID => Device_ID,
               Event_ID  => Event_ID,
               CPU       => Target_CPU);
         end;
      end loop;

      Issue_SYNC (Units (ITS_Idx), Target_CPU);
      Release_ITS_Lock (Saved_DAIF);

      Doorbell_Phys := Units (ITS_Idx).Phys_Base + GITS_TRANSLATER_Off;
      Event_Base := 0;
      Success := True;

      print ("GICv3-ITS: bound dev=");
      print (Natural (Device_ID));
      print (" vec=");
      print (Head);
      print ("..");
      print (Head + Count - 1);
      print (" -> LPI ");
      print (Natural (First_LPI + Unsigned_32 (Head - Device_Vector_ABI.First_Vector)));
      print (" cpu=");
      println (Target_CPU);
   end Bind_Device_Vectors;

   procedure Disable_Vector (Vec : Device_Vector_ABI.Device_Vector) is
      Saved_DAIF : Unsigned_64;
      B          : Vector_Binding_Rec;
      LPI        : Unsigned_32;
   begin
      if not ITS_Enabled then
         return;
      end if;
      Acquire_ITS_Lock (Saved_DAIF);
      B := Vector_Bindings (Vec);
      if B.Active then
         LPI := First_LPI + Unsigned_32 (Vec - Device_Vector_ABI.First_Vector);
         Set_LPI_Enable (LPI, Enable => False);
         Issue_INV (Units (B.ITS_Idx), B.Device_ID, B.Event_ID);
         Issue_DISCARD (Units (B.ITS_Idx), B.Device_ID, B.Event_ID);
         Issue_SYNC (Units (B.ITS_Idx), B.CPU);
         Vector_Bindings (Vec).Active := False;
      end if;
      Release_ITS_Lock (Saved_DAIF);
   end Disable_Vector;

   procedure Export_Hot_Swap_State (Dest : out Hot_Swap_State) is
   begin
      Dest.Enabled         := ITS_Enabled;
      Dest.LPI_ID_Bits     := LPI_ID_Bits;
      Dest.Prop_Phys       := Prop_Phys;
      Dest.Unit_Count      := Unit_Count;
      Dest.Mapped_Devices  := Mapped_Devices;
      Dest.Vector_Bindings := Vector_Bindings;
      for I in Units'Range loop
         Dest.Units (I) :=
           (Active          => Units (I).Active,
            ITS_ID          => Units (I).ITS_ID,
            Phys_Base       => Units (I).Phys_Base,
            PTA             => Units (I).PTA,
            ITT_Entry_Bytes => Units (I).ITT_Entry_Bytes,
            EventID_Bits    => Units (I).EventID_Bits,
            DeviceID_Bits   => Units (I).DeviceID_Bits,
            Cmd_Phys        => Units (I).Cmd_Phys,
            Cmd_Write_Off   => Units (I).Cmd_Write_Off,
            Dev_Indirect    => Units (I).Dev_Indirect,
            Dev_L1_Phys     => Units (I).Dev_L1_Phys,
            Dev_Page_Bytes  => Units (I).Dev_Page_Bytes,
            Dev_Page_Order  => Units (I).Dev_Page_Order,
            Dev_Entry_Bytes => Units (I).Dev_Entry_Bytes,
            Dev_L1_Entries  => Units (I).Dev_L1_Entries,
            Dev_L2_Entries  => Units (I).Dev_L2_Entries,
            Dev_Max_IDs     => Units (I).Dev_Max_IDs);
      end loop;
      for C in 0 .. Max_CPUs - 1 loop
         if CPU_Pend_Virt (C) /= System.Null_Address then
            Dest.CPU_Pend_Phys (C) := Unsigned_64 (Virtmem.V2P (CPU_Pend_Virt (C)));
         else
            Dest.CPU_Pend_Phys (C) := 0;
         end if;
         if CPU_RD_Virt (C) /= 0 then
            Dest.CPU_RD_Phys (C) := CPU_RD_Virt (C) - Linear_Base;
         else
            Dest.CPU_RD_Phys (C) := 0;
         end if;
         Dest.CPU_Proc_Num (C) := CPU_Proc_Num (C);
      end loop;
   end Export_Hot_Swap_State;

   procedure Adopt_Hot_Swap_State (Saved : Hot_Swap_State) is
      function Map_IO_Frame is new Mem_mgr.mapIOFrame (BuddyAllocator.allocFrame);
   begin
      ITS_Enabled     := Saved.Enabled;
      LPI_ID_Bits     := Saved.LPI_ID_Bits;
      Prop_Phys       := Saved.Prop_Phys;
      Prop_Virt       :=
        (if Saved.Prop_Phys /= 0
         then Virtmem.P2Va (Virtmem.PhysAddress (Saved.Prop_Phys))
         else System.Null_Address);
      Unit_Count      := Saved.Unit_Count;
      Mapped_Devices  := Saved.Mapped_Devices;
      Vector_Bindings := Saved.Vector_Bindings;
      for I in Units'Range loop
         declare
            W : ITS_Unit_Wire renames Saved.Units (I);
         begin
            if W.Active and then W.Phys_Base >= 16#4000_0000# - (Acpi_Its.ITS_MMIO_Bytes - 1) then
               for Pg in 0 .. Natural (Acpi_Its.ITS_MMIO_Bytes / 4096) - 1 loop
                  declare
                     Mapped : constant Boolean :=
                       Map_IO_Frame
                         (Virtmem.PhysAddress (W.Phys_Base + Unsigned_64 (Pg) * 4096),
                          Virtmem.PG_IO);
                     pragma Unreferenced (Mapped);
                  begin
                     null;
                  end;
               end loop;
            end if;
            Units (I) :=
              (Active          => W.Active,
               ITS_ID          => W.ITS_ID,
               Phys_Base       => W.Phys_Base,
               Virt_Base       =>
                 (if W.Phys_Base /= 0 then Linear_Base + W.Phys_Base else 0),
               PTA             => W.PTA,
               ITT_Entry_Bytes => W.ITT_Entry_Bytes,
               EventID_Bits    => W.EventID_Bits,
               DeviceID_Bits   => W.DeviceID_Bits,
               Cmd_Virt        =>
                 (if W.Cmd_Phys /= 0
                  then Virtmem.P2Va (Virtmem.PhysAddress (W.Cmd_Phys))
                  else System.Null_Address),
               Cmd_Phys        => W.Cmd_Phys,
               Cmd_Write_Off   => W.Cmd_Write_Off,
               Dev_Indirect    => W.Dev_Indirect,
               Dev_L1_Virt     =>
                 (if W.Dev_L1_Phys /= 0
                  then Virtmem.P2Va (Virtmem.PhysAddress (W.Dev_L1_Phys))
                  else System.Null_Address),
               Dev_L1_Phys     => W.Dev_L1_Phys,
               Dev_Page_Bytes  => W.Dev_Page_Bytes,
               Dev_Page_Order  => W.Dev_Page_Order,
               Dev_Entry_Bytes => W.Dev_Entry_Bytes,
               Dev_L1_Entries  => W.Dev_L1_Entries,
               Dev_L2_Entries  => W.Dev_L2_Entries,
               Dev_Max_IDs     => W.Dev_Max_IDs);
         end;
      end loop;
      for C in 0 .. Max_CPUs - 1 loop
         CPU_Pend_Virt (C) :=
           (if Saved.CPU_Pend_Phys (C) /= 0
            then Virtmem.P2Va (Virtmem.PhysAddress (Saved.CPU_Pend_Phys (C)))
            else System.Null_Address);
         CPU_RD_Virt (C) :=
           (if Saved.CPU_RD_Phys (C) /= 0
            then Linear_Base + Saved.CPU_RD_Phys (C)
            else 0);
         CPU_Proc_Num (C) := Saved.CPU_Proc_Num (C);
      end loop;
   end Adopt_Hot_Swap_State;

end GICv3_ITS;
