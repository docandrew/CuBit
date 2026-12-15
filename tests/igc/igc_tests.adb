pragma Ada_2022;
with Ada.Text_IO;
with Interfaces; use Interfaces;
with IGC_HW;

procedure IGC_Tests is
   package HW renames IGC_HW;
   use type HW.MAC_Bytes;
   Checks : Natural := 0;

   procedure Expect (Cond : Boolean; Label : String) is
   begin
      Checks := Checks + 1;
      if not Cond then
         raise Program_Error with "FAIL: " & Label;
      end if;
   end Expect;

begin
   --  1. Link decoding (down, 10, 100, 1000, 2500 Mbps, half/full duplex).
   declare
      L0 : constant HW.Link_Info := HW.Decode_Link (0);
      L1 : constant HW.Link_Info := HW.Decode_Link (HW.STATUS_LU or HW.STATUS_FD);
      L2 : constant HW.Link_Info := HW.Decode_Link (HW.STATUS_LU or HW.STATUS_SPEED_100 or HW.STATUS_FD);
      L3 : constant HW.Link_Info := HW.Decode_Link (HW.STATUS_LU or HW.STATUS_SPEED_1000 or HW.STATUS_FD);
      L4 : constant HW.Link_Info :=
        HW.Decode_Link (HW.STATUS_LU or HW.STATUS_SPEED_1000 or HW.STATUS_SPEED_2500 or HW.STATUS_FD);
   begin
      Expect (not L0.Up and then L0.Speed_Mbps = 0, "link down");
      Expect (L1.Up and then L1.Speed_Mbps = 10 and then L1.Full_Duplex, "link 10F");
      Expect (L2.Up and then L2.Speed_Mbps = 100 and then L2.Full_Duplex, "link 100F");
      Expect (L3.Up and then L3.Speed_Mbps = 1_000 and then L3.Full_Duplex, "link 1000F");
      Expect (L4.Up and then L4.Speed_Mbps = 2_500 and then L4.Full_Duplex, "link 2500F");
   end;

   --  2. MAC address decoding & validation.
   declare
      M : constant HW.MAC_Bytes := HW.Decode_MAC (16#4433_2210#, 16#8000_6655#);
      Z : constant HW.MAC_Bytes := HW.Decode_MAC (0, 0);
      G : constant HW.MAC_Bytes := HW.Decode_MAC (16#4433_2211#, 16#8000_6655#);
   begin
      Expect (M = [16#10#, 16#22#, 16#33#, 16#44#, 16#55#, 16#66#], "MAC little-endian bytes");
      Expect (HW.Is_Assignable_MAC (M), "valid unicast MAC");
      Expect (not HW.Is_Assignable_MAC (Z), "zero MAC rejected");
      Expect (not HW.Is_Assignable_MAC (G), "multicast MAC rejected");
   end;

   --  3. DMA layout disjointness and bounds.
   Expect (HW.Required_DMA_Bytes <= 524_288, "DMA fits inside 512 KiB");
   Expect (HW.RX_Buf_Offset (0) = 8_192, "RX buf 0 offset");
   Expect (HW.RX_Buf_Offset (HW.Ring_Size - 1) + HW.Buf_Stride = HW.TX_Bufs_Offset, "RX/TX contiguous");
   Expect (HW.TX_Buf_Offset (HW.Ring_Size - 1) + HW.Buf_Stride = HW.Required_DMA_Bytes, "TX end matches total");

   --  4. Advanced TX & RX descriptor codecs.
   declare
      TX : constant HW.Desc_Words := HW.Build_Adv_TX_Desc (16#0000_0001_2345_6000#, 1_514);
      RX : constant HW.Desc_Words := HW.Build_Adv_RX_Desc (16#0000_0001_ABCD_E800#);
      W0 : constant HW.RX_Completion := HW.Decode_Adv_RX_WB (0, 64);
      W1 : constant HW.RX_Completion := HW.Decode_Adv_RX_WB (HW.RXD_STAT_DD or HW.RXD_STAT_EOP, 1_514);
      W2 : constant HW.RX_Completion :=
        HW.Decode_Adv_RX_WB (HW.RXD_STAT_DD or HW.RXD_STAT_EOP or HW.RXD_ERR_RXE_Mask, 100);
      W3 : constant HW.RX_Completion := HW.Decode_Adv_RX_WB (HW.RXD_STAT_DD or HW.RXD_STAT_EOP, 8);
   begin
      Expect (TX (0) = 16#2345_6000# and then TX (1) = 1, "TX 64-bit phys");
      Expect ((TX (2) and 16#FFFF#) = 1_514, "TX length field");
      Expect (TX (3) = Shift_Left (Unsigned_32'(1_514), 14), "TX paylen field");
      Expect (RX (0) = 16#ABCD_E800# and then RX (1) = 1 and then RX (2) = 0 and then RX (3) = 0, "RX desc");
      Expect (not W0.Ready and then not W0.OK, "RX not ready");
      Expect (W1.Ready and then W1.OK and then W1.Length = 1_514, "RX valid frame");
      Expect (W2.Ready and then not W2.OK, "RX error frame rejected");
      Expect (W3.Ready and then not W3.OK, "RX runt rejected");
      Expect (HW.TX_Desc_Done (1) and then not HW.TX_Desc_Done (0), "TX DD bit");
   end;

   --  5. TX & RX ring wrap-around state machines (200 iterations > 3 full wraps).
   declare
      T        : HW.TX_Ring_State;
      R        : HW.RX_Ring_State;
      Slot     : HW.Ring_Index;
      Tail     : HW.Ring_Index;
      Rearm_At : HW.Ring_Index;
   begin
      Expect (HW.TX_Valid (T) and then HW.TX_Has_Space (T), "TX init");
      Expect (HW.RX_Valid (R), "RX init");
      for I in 1 .. 200 loop
         HW.TX_Reserve (T, Slot, Tail);
         Expect (HW.TX_Valid (T) and then Slot = (I - 1) mod HW.Ring_Size, "TX reserve");
         HW.TX_Complete_One (T);
         Expect (HW.TX_Valid (T) and then T.In_Flight = 0, "TX complete");
         HW.RX_Advance_One (R, Rearm_At, Tail);
         Expect (HW.RX_Valid (R) and then Rearm_At = (I - 1) mod HW.Ring_Size and then Tail = Rearm_At, "RX advance");
      end loop;
   end;

   Ada.Text_IO.Put_Line ("PASS igc hosted suite:" & Natural'Image (Checks) & " checks");
end IGC_Tests;
