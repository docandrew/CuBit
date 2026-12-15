------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure-SPARK Intel I225/I226 (igc) hardware codec & ring implementation.
------------------------------------------------------------------------------
pragma Ada_2022;

package body IGC_HW with SPARK_Mode is

   function Decode_Link (Status_Reg : Unsigned_32) return Link_Info is
      Up : constant Boolean := (Status_Reg and STATUS_LU) /= 0;
      FD : constant Boolean := (Status_Reg and STATUS_FD) /= 0;
      Sp : Natural range 0 .. 2_500;
   begin
      if not Up then
         return (Up => False, Full_Duplex => False, Speed_Mbps => 0);
      end if;
      if (Status_Reg and STATUS_SPEED_1000) /= 0 then
         if (Status_Reg and STATUS_SPEED_2500) /= 0 then
            Sp := 2_500;
         else
            Sp := 1_000;
         end if;
      elsif (Status_Reg and STATUS_SPEED_100) /= 0 then
         Sp := 100;
      else
         Sp := 10;
      end if;
      return (Up => True, Full_Duplex => FD, Speed_Mbps => Sp);
   end Decode_Link;

   function Decode_MAC (RAL, RAH : Unsigned_32) return MAC_Bytes is
   begin
      return
        [0 => Unsigned_8 (RAL and 16#FF#),
         1 => Unsigned_8 (Shift_Right (RAL, 8) and 16#FF#),
         2 => Unsigned_8 (Shift_Right (RAL, 16) and 16#FF#),
         3 => Unsigned_8 (Shift_Right (RAL, 24) and 16#FF#),
         4 => Unsigned_8 (RAH and 16#FF#),
         5 => Unsigned_8 (Shift_Right (RAH, 8) and 16#FF#)];
   end Decode_MAC;

   function Build_Adv_TX_Desc
     (Buf_Phys : Unsigned_64;
      Length   : Frame_Length) return Desc_Words
   is
      Cmd_Type_Len : constant Unsigned_32 :=
        ADVTXD_DTYP_DATA
        or ADVTXD_DCMD_DEXT
        or ADVTXD_DCMD_EOP
        or ADVTXD_DCMD_IFCS
        or ADVTXD_DCMD_RS
        or Unsigned_32 (Length);
      OL_Info      : constant Unsigned_32 :=
        Shift_Left (Unsigned_32 (Length), 14);
   begin
      return
        [0 => Unsigned_32 (Buf_Phys and 16#FFFF_FFFF#),
         1 => Unsigned_32 (Shift_Right (Buf_Phys, 32) and 16#FFFF_FFFF#),
         2 => Cmd_Type_Len,
         3 => OL_Info];
   end Build_Adv_TX_Desc;

   function Decode_Adv_RX_WB
     (Status_Error : Unsigned_32;
      Len_VLAN     : Unsigned_32) return RX_Completion
   is
      DD    : constant Boolean := (Status_Error and RXD_STAT_DD) /= 0;
      EOP   : constant Boolean := (Status_Error and RXD_STAT_EOP) /= 0;
      Err   : constant Boolean := (Status_Error and RXD_ERR_RXE_Mask) /= 0;
      Bytes : constant Natural range 0 .. 65_535 := Natural (Len_VLAN and 16#FFFF#);
   begin
      if not DD then
         return (Ready => False, OK => False, Length => 0);
      end if;
      if EOP and then not Err and then Bytes in Min_Eth_Frame .. Max_Eth_Frame then
         return (Ready => True, OK => True, Length => Bytes);
      end if;
      return (Ready => True, OK => False, Length => Bytes);
   end Decode_Adv_RX_WB;

   procedure TX_Reserve
     (R        : in out TX_Ring_State;
      Slot     : out Ring_Index;
      New_Tail : out Ring_Index)
   is
   begin
      Slot          := R.Next_Submit;
      R.Next_Submit := Next_Index (R.Next_Submit);
      R.In_Flight   := R.In_Flight + 1;
      New_Tail      := R.Next_Submit;
   end TX_Reserve;

   procedure TX_Complete_One (R : in out TX_Ring_State) is
   begin
      R.Next_Clean := Next_Index (R.Next_Clean);
      R.In_Flight  := R.In_Flight - 1;
   end TX_Complete_One;

   procedure RX_Advance_One
     (R        : in out RX_Ring_State;
      Rearm_At : out Ring_Index;
      New_Tail : out Ring_Index)
   is
   begin
      Rearm_At     := R.Next_Clean;
      R.Tail       := R.Next_Clean;
      R.Next_Clean := Next_Index (R.Next_Clean);
      New_Tail     := R.Tail;
   end RX_Advance_One;

end IGC_HW;
