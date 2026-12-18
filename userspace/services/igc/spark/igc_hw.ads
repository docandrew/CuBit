------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure-SPARK Intel I225/I226 (igc, PCI 8086:125B/125C/15F2/15F3) register
--  definitions, DMA ring layout, link decoder, advanced RX/TX descriptor
--  codecs, and ring index state machines.
--  Linux reference: drivers/net/ethernet/intel/igc/{igc_regs.h,igc_defines.h,
--  igc_base.h,igc_main.c,igc_mac.c}.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package IGC_HW with SPARK_Mode, Pure is

   ---------------------------------------------------------------------------
   --  MMIO Register Offsets (BAR0 = 128 KiB)
   ---------------------------------------------------------------------------
   BAR0_Required_Bytes : constant Unsigned_64 := 131_072; -- 128 KiB

   Reg_CTRL            : constant Unsigned_32 := 16#00000#;
   Reg_STATUS          : constant Unsigned_32 := 16#00008#;
   Reg_EECD            : constant Unsigned_32 := 16#00010#;
   Reg_CTRL_EXT        : constant Unsigned_32 := 16#00018#;
   Reg_RCTL            : constant Unsigned_32 := 16#00100#;
   Reg_TCTL            : constant Unsigned_32 := 16#00400#;
   Reg_TIPG            : constant Unsigned_32 := 16#00410#;
   Reg_ICR             : constant Unsigned_32 := 16#01500#;
   Reg_IMS             : constant Unsigned_32 := 16#01508#;
   Reg_IMC             : constant Unsigned_32 := 16#0150C#;
   Reg_IAM             : constant Unsigned_32 := 16#01510#;
   Reg_GPIE            : constant Unsigned_32 := 16#01514#;
   Reg_EICS            : constant Unsigned_32 := 16#01520#;
   Reg_EIMS            : constant Unsigned_32 := 16#01524#;
   Reg_EIMC            : constant Unsigned_32 := 16#01528#;
   Reg_EIAC            : constant Unsigned_32 := 16#0152C#;
   Reg_EIAM            : constant Unsigned_32 := 16#01530#;
   Reg_EICR            : constant Unsigned_32 := 16#01580#;
   Reg_EITR0           : constant Unsigned_32 := 16#01680#;
   Reg_IVAR0           : constant Unsigned_32 := 16#01700#;
   Reg_IVAR_MISC       : constant Unsigned_32 := 16#01740#;
   Reg_RXCSUM          : constant Unsigned_32 := 16#05000#;
   Reg_RLPML           : constant Unsigned_32 := 16#05004#;
   Reg_MTA_Base        : constant Unsigned_32 := 16#05200#;
   MTA_Entries         : constant := 128;
   Reg_RAL0            : constant Unsigned_32 := 16#05400#;
   Reg_RAH0            : constant Unsigned_32 := 16#05404#;
   Reg_MRQC            : constant Unsigned_32 := 16#05818#;

   --  RX Queue 0 registers (stride 0x40 per queue).
   Reg_RDBAL0          : constant Unsigned_32 := 16#0C000#;
   Reg_RDBAH0          : constant Unsigned_32 := 16#0C004#;
   Reg_RDLEN0          : constant Unsigned_32 := 16#0C008#;
   Reg_SRRCTL0         : constant Unsigned_32 := 16#0C00C#;
   Reg_RDH0            : constant Unsigned_32 := 16#0C010#;
   Reg_RDT0            : constant Unsigned_32 := 16#0C018#;
   Reg_RXDCTL0         : constant Unsigned_32 := 16#0C028#;

   --  TX Queue 0 registers (stride 0x40 per queue).
   Reg_TDBAL0          : constant Unsigned_32 := 16#0E000#;
   Reg_TDBAH0          : constant Unsigned_32 := 16#0E004#;
   Reg_TDLEN0          : constant Unsigned_32 := 16#0E008#;
   Reg_TDH0            : constant Unsigned_32 := 16#0E010#;
   Reg_TDT0            : constant Unsigned_32 := 16#0E018#;
   Reg_TXDCTL0         : constant Unsigned_32 := 16#0E028#;

   ---------------------------------------------------------------------------
   --  Register Bitfields (igc_defines.h / igc_base.h / igc.h)
   ---------------------------------------------------------------------------
   CTRL_FD             : constant Unsigned_32 := 16#0000_0001#;
   CTRL_SLU            : constant Unsigned_32 := 16#0000_0040#;
   CTRL_FRCSPD         : constant Unsigned_32 := 16#0000_0800#;
   CTRL_FRCDPX         : constant Unsigned_32 := 16#0000_1000#;
   CTRL_RST            : constant Unsigned_32 := 16#0400_0000#;
   CTRL_EXT_DRV_LOAD   : constant Unsigned_32 := 16#1000_0000#;
   EECD_AUTO_RD        : constant Unsigned_32 := 16#0000_0200#;

   STATUS_FD           : constant Unsigned_32 := 16#0000_0001#;
   STATUS_LU           : constant Unsigned_32 := 16#0000_0002#;
   STATUS_SPEED_100    : constant Unsigned_32 := 16#0000_0040#;
   STATUS_SPEED_1000   : constant Unsigned_32 := 16#0000_0080#;
   STATUS_SPEED_2500   : constant Unsigned_32 := 16#0040_0000#;

   RAH_AV              : constant Unsigned_32 := 16#8000_0000#;

   RCTL_EN             : constant Unsigned_32 := 16#0000_0002#;
   RCTL_MPE            : constant Unsigned_32 := 16#0000_0010#;
   RCTL_LPE            : constant Unsigned_32 := 16#0000_0020#;
   RCTL_BAM            : constant Unsigned_32 := 16#0000_8000#;
   RCTL_SECRC          : constant Unsigned_32 := 16#0400_0000#;
   RCTL_Enable_Value   : constant Unsigned_32 :=
     RCTL_EN or RCTL_BAM or RCTL_MPE or RCTL_LPE or RCTL_SECRC;

   --  2 KiB packet buffer (2 in 1 KiB units) + Advanced 1-buffer descriptor (1 << 25).
   SRRCTL_2K_Adv_OneBuf : constant Unsigned_32 := 16#0200_0002#;

   --  PTHRESH=8, HTHRESH=8, WTHRESH=1 (immediate writeback), QUEUE_ENABLE (bit 25).
   RXDCTL_QUEUE_ENABLE : constant Unsigned_32 := 16#0200_0000#;
   RXDCTL_Enable_Value : constant Unsigned_32 := 16#0201_0808#;

   TCTL_EN             : constant Unsigned_32 := 16#0000_0002#;
   TCTL_PSP            : constant Unsigned_32 := 16#0000_0008#;
   TCTL_RTLC           : constant Unsigned_32 := 16#0100_0000#;
   TCTL_Enable_Value   : constant Unsigned_32 := 16#0103_F0FA#; -- EN|PSP|RTLC|CT=15|COLD=63
   TIPG_Default        : constant Unsigned_32 := 16#0060_2008#;

   --  PTHRESH=8, HTHRESH=1, WTHRESH=1 (immediate DD writeback), QUEUE_ENABLE (bit 25).
   TXDCTL_QUEUE_ENABLE : constant Unsigned_32 := 16#0200_0000#;
   TXDCTL_Enable_Value : constant Unsigned_32 := 16#0201_0108#;

   --  Interrupt masks and MSI-X routing (all queue 0 RX/TX + Misc -> vector 0).
   IMS_TXDW            : constant Unsigned_32 := 16#0000_0001#;
   IMS_LSC             : constant Unsigned_32 := 16#0000_0004#;
   IMS_RXDMT0          : constant Unsigned_32 := 16#0000_0010#;
   IMS_RXT0            : constant Unsigned_32 := 16#0000_0080#;
   IMS_Enable_MSI      : constant Unsigned_32 :=
     IMS_TXDW or IMS_LSC or IMS_RXDMT0 or IMS_RXT0;
   IMS_Enable_MSIX     : constant Unsigned_32 := IMS_LSC or IMS_TXDW or IMS_RXT0;
   GPIE_MSIX_Enable    : constant Unsigned_32 := 16#C000_0011#; -- MSIX|PBA|EIAME|NSICR
   IVAR0_Q0_Vec0       : constant Unsigned_32 := 16#0000_8080#; -- RX0=vec0|V, TX0=vec0|V
   IVAR_MISC_Vec0      : constant Unsigned_32 := 16#0000_8000#; -- Other=vec0|V

   --  Advanced TX descriptor command/status bits (igc_base.h).
   ADVTXD_DTYP_DATA    : constant Unsigned_32 := 16#0030_0000#;
   ADVTXD_DCMD_EOP     : constant Unsigned_32 := 16#0100_0000#;
   ADVTXD_DCMD_IFCS    : constant Unsigned_32 := 16#0200_0000#;
   ADVTXD_DCMD_RS      : constant Unsigned_32 := 16#0800_0000#;
   ADVTXD_DCMD_DEXT    : constant Unsigned_32 := 16#2000_0000#;
   TXD_STAT_DD         : constant Unsigned_32 := 16#0000_0001#;

   --  Advanced RX writeback status/error bits (igc_defines.h).
   RXD_STAT_DD         : constant Unsigned_32 := 16#0000_0001#;
   RXD_STAT_EOP        : constant Unsigned_32 := 16#0000_0002#;
   RXD_ERR_RXE_Mask    : constant Unsigned_32 := 16#F000_0000#; -- bits [31:28] fatal RX errors

   ---------------------------------------------------------------------------
   --  DMA Region Layout (512 KiB contiguous, all regions disjoint & aligned)
   ---------------------------------------------------------------------------
   Ring_Size           : constant := 64; -- power of 2, 64 * 16 = 1024 B (128-B aligned)
   Desc_Bytes          : constant := 16;
   Ring_Bytes          : constant := Ring_Size * Desc_Bytes; -- 1,024 B
   Buf_Stride          : constant := 2_048;
   Max_Eth_Frame       : constant := 1_518;
   Min_Eth_Frame       : constant := 14;

   RX_Ring_Offset      : constant Unsigned_64 := 0;
   TX_Ring_Offset      : constant Unsigned_64 := 4_096;
   RX_Bufs_Offset      : constant Unsigned_64 := 8_192;
   TX_Bufs_Offset      : constant Unsigned_64 :=
     RX_Bufs_Offset + Unsigned_64 (Ring_Size) * Unsigned_64 (Buf_Stride); -- 139,264
   Required_DMA_Bytes  : constant Unsigned_64 :=
     TX_Bufs_Offset + Unsigned_64 (Ring_Size) * Unsigned_64 (Buf_Stride); -- 270,336

   subtype Ring_Index is Natural range 0 .. Ring_Size - 1;
   subtype Frame_Length is Natural range Min_Eth_Frame .. Max_Eth_Frame;

   function Next_Index (I : Ring_Index) return Ring_Index is
     ((I + 1) mod Ring_Size);

   function RX_Buf_Offset (I : Ring_Index) return Unsigned_64 is
     (RX_Bufs_Offset + Unsigned_64 (I) * Unsigned_64 (Buf_Stride))
     with Post => RX_Buf_Offset'Result + Buf_Stride <= TX_Bufs_Offset;

   function TX_Buf_Offset (I : Ring_Index) return Unsigned_64 is
     (TX_Bufs_Offset + Unsigned_64 (I) * Unsigned_64 (Buf_Stride))
     with Post => TX_Buf_Offset'Result >= TX_Bufs_Offset
                  and then TX_Buf_Offset'Result + Buf_Stride <= Required_DMA_Bytes;

   ---------------------------------------------------------------------------
   --  Hardware Link & MAC Decoders
   ---------------------------------------------------------------------------
   type MAC_Bytes is array (0 .. 5) of Unsigned_8;

   type Link_Info is record
      Up          : Boolean := False;
      Full_Duplex : Boolean := False;
      Speed_Mbps  : Natural range 0 .. 2_500 := 0;
   end record;

   function Decode_Link (Status_Reg : Unsigned_32) return Link_Info
     with Post => (if not Decode_Link'Result.Up then Decode_Link'Result.Speed_Mbps = 0);

   function Decode_MAC (RAL, RAH : Unsigned_32) return MAC_Bytes;

   function Is_Assignable_MAC (M : MAC_Bytes) return Boolean is
     ((M (0) and 16#01#) = 0
      and then (M (0) /= 0 or else M (1) /= 0 or else M (2) /= 0
                or else M (3) /= 0 or else M (4) /= 0 or else M (5) /= 0));

   ---------------------------------------------------------------------------
   --  16-Byte Advanced TX / RX Descriptor Codecs
   ---------------------------------------------------------------------------
   type Desc_Words is array (0 .. 3) of Unsigned_32;

   function Build_Adv_TX_Desc
     (Buf_Phys : Unsigned_64;
      Length   : Frame_Length) return Desc_Words
     with Post => (Build_Adv_TX_Desc'Result (2) and ADVTXD_DCMD_EOP) /= 0
                  and then (Build_Adv_TX_Desc'Result (2) and ADVTXD_DCMD_RS) /= 0
                  and then (Build_Adv_TX_Desc'Result (2) and ADVTXD_DCMD_DEXT) /= 0;

   function Build_Adv_RX_Desc (Buf_Phys : Unsigned_64) return Desc_Words is
     ([0 => Unsigned_32 (Buf_Phys and 16#FFFF_FFFF#),
       1 => Unsigned_32 (Shift_Right (Buf_Phys, 32) and 16#FFFF_FFFF#),
       2 => 0,
       3 => 0]);

   type RX_Completion is record
      Ready  : Boolean := False;
      OK     : Boolean := False;
      Length : Natural range 0 .. 65_535 := 0;
   end record;

   function Decode_Adv_RX_WB
     (Status_Error : Unsigned_32;
      Len_VLAN     : Unsigned_32) return RX_Completion
     with Post => (if Decode_Adv_RX_WB'Result.OK then
                     Decode_Adv_RX_WB'Result.Ready
                     and then Decode_Adv_RX_WB'Result.Length in Min_Eth_Frame .. Max_Eth_Frame);

   function TX_Desc_Done (Status_Word : Unsigned_32) return Boolean is
     ((Status_Word and TXD_STAT_DD) /= 0);

   ---------------------------------------------------------------------------
   --  Pure-SPARK TX & RX Ring State Machines
   ---------------------------------------------------------------------------
   type TX_Ring_State is record
      Next_Submit : Ring_Index := 0;
      Next_Clean  : Ring_Index := 0;
      In_Flight   : Natural range 0 .. Ring_Size - 1 := 0;
   end record;

   function TX_Valid (R : TX_Ring_State) return Boolean is
     (R.In_Flight = (R.Next_Submit + Ring_Size - R.Next_Clean) mod Ring_Size);

   function TX_Has_Space (R : TX_Ring_State) return Boolean is
     (TX_Valid (R) and then R.In_Flight < Ring_Size - 1);

   procedure TX_Reserve
     (R        : in out TX_Ring_State;
      Slot     : out Ring_Index;
      New_Tail : out Ring_Index)
     with Pre  => TX_Has_Space (R),
          Post => TX_Valid (R)
                  and then R.In_Flight = R.In_Flight'Old + 1
                  and then New_Tail = R.Next_Submit;

   procedure TX_Complete_One (R : in out TX_Ring_State)
     with Pre  => TX_Valid (R) and then R.In_Flight > 0,
          Post => TX_Valid (R) and then R.In_Flight = R.In_Flight'Old - 1;

   type RX_Ring_State is record
      Next_Clean : Ring_Index := 0;
      Tail       : Ring_Index := Ring_Size - 1;
   end record;

   function RX_Valid (R : RX_Ring_State) return Boolean is
     (R.Tail = (R.Next_Clean + Ring_Size - 1) mod Ring_Size);

   procedure RX_Advance_One
     (R        : in out RX_Ring_State;
      Rearm_At : out Ring_Index;
      New_Tail : out Ring_Index)
     with Pre  => RX_Valid (R),
          Post => RX_Valid (R)
                  and then Rearm_At = R.Next_Clean'Old
                  and then New_Tail = R.Tail;

end IGC_HW;
