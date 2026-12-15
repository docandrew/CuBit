pragma Ada_2022;

package body XHCI_Isoch with
   SPARK_Mode => On
is
   EP_INTERVAL_SHIFT : constant := 16;
   EP_TYPE_SHIFT     : constant := 3;
   EP_BURST_SHIFT    : constant := 8;
   EP_PACKET_SHIFT   : constant := 16;
   EP_ESIT_SHIFT     : constant := 16;

   function Isoch_Interval
     (S          : XHCI_Topology.Speed;
      Descriptor : Unsigned_8) return Unsigned_32
   is
      B : constant Natural := Natural'Max (1, Natural'Min (16, Natural (Descriptor)));
   begin
      if S in XHCI_Topology.High_Speed | XHCI_Topology.Super_Speed then
         return Unsigned_32 (B - 1);
      else
         --  Full-Speed Isoch: 1 ms = 8 microframes = 2**3 * 125 us.
         return Unsigned_32 (Natural'Min (15, B + 2));
      end if;
   end Isoch_Interval;

   function Build_Context_Words
     (S          : XHCI_Topology.Speed;
      Is_Input   : Boolean;
      Packet     : Packet_Size;
      Burst      : Burst_Count;
      Descriptor : Unsigned_8) return Endpoint_Context_Words
   is
      Exp     : constant Unsigned_32 := Isoch_Interval (S, Descriptor);
      EP_Type : constant Unsigned_32 :=
        (if Is_Input then EP_TYPE_ISOCH_IN else EP_TYPE_ISOCH_OUT);
      ESIT    : constant Unsigned_32 := Max_ESIT_Payload (Packet, Burst);
   begin
      --  DW0: Interval in bits 23:16 (Mult = 0; High-Speed additional
      --  transactions encoded in MaxBurstSize per xHCI 1.2 section 4.8.2).
      --  DW1: CErr = 0 (bits 2:1), EP_Type (bits 5:3), MaxBurstSize (bits 15:8),
      --       MaxPacketSize (bits 31:16).
      --  DW4: Average TRB Length (bits 15:0) = ESIT, Max ESIT Payload Lo (bits 31:16) = ESIT.
      return
        (DW0 => Shift_Left (Exp, EP_INTERVAL_SHIFT),
         DW1 => Shift_Left (EP_Type, EP_TYPE_SHIFT)
                or Shift_Left (Unsigned_32 (Burst), EP_BURST_SHIFT)
                or Shift_Left (Unsigned_32 (Packet), EP_PACKET_SHIFT),
         DW4 => ESIT or Shift_Left (ESIT, EP_ESIT_SHIFT));
   end Build_Context_Words;
end XHCI_Isoch;
