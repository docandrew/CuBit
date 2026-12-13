------------------------------------------------------------------------------
--  CuBit SPARK-Proved xHCI 1.2 Isochronous Endpoint & TRB Helpers
--
--  Implements xHCI 1.2 Section 6.2.3 (Isochronous Endpoint Context: CErr=0,
--  EP_Type=1/5, MaxBurstSize, Max ESIT Payload, Table 6-12 Isoch Interval)
--  and Section 6.4.1.3 (Isoch Transfer TRB with Start Isoch ASAP / SIA).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with XHCI_Topology;

package XHCI_Isoch with
   SPARK_Mode => On
is
   EP_TYPE_ISOCH_OUT : constant Unsigned_32 := 1;
   EP_TYPE_ISOCH_IN  : constant Unsigned_32 := 5;

   TRB_ISOCH         : constant Unsigned_32 := 5;
   TRB_SIA           : constant Unsigned_32 := 2 ** 31;  --  Start Isoch ASAP
   TRB_IOC           : constant Unsigned_32 := 2 ** 5;
   TRB_ISP           : constant Unsigned_32 := 2 ** 2;

   COMP_RING_OVERRUN  : constant Unsigned_32 := 25;
   COMP_RING_UNDERRUN : constant Unsigned_32 := 26;

   subtype Packet_Size is Natural range 1 .. 1024;
   subtype Burst_Count is Natural range 0 .. 2;

   type Endpoint_Context_Words is record
      DW0 : Unsigned_32 := 0;
      DW1 : Unsigned_32 := 0;
      DW4 : Unsigned_32 := 0;
   end record;

   --  xHCI 1.2 Table 6-12: Isochronous endpoint Interval (2**Interval * 125 us).
   --  HS/SS: bInterval is 1..16 -> exponent = bInterval - 1 (0..15).
   --  FS:    bInterval is 1..16 (2**(bInterval-1) ms) -> exponent = bInterval + 2 (3..18).
   function Isoch_Interval
     (S          : XHCI_Topology.Speed;
      Descriptor : Unsigned_8) return Unsigned_32
   with Post => Isoch_Interval'Result <= 15;

   --  Max ESIT Payload = (MaxBurstSize + 1) * MaxPacketSize (bytes per service interval).
   function Max_ESIT_Payload
     (Packet : Packet_Size;
      Burst  : Burst_Count) return Unsigned_32
   is (Unsigned_32 (Burst + 1) * Unsigned_32 (Packet))
   with Post => Max_ESIT_Payload'Result in 1 .. 3_072;

   --  Build xHCI 1.2 Section 6.2.3 Endpoint Context DW0, DW1, DW4 for an
   --  Isochronous IN or OUT endpoint (CErr MUST be 0 per 6.2.3.4).
   function Build_Context_Words
     (S          : XHCI_Topology.Speed;
      Is_Input   : Boolean;
      Packet     : Packet_Size;
      Burst      : Burst_Count;
      Descriptor : Unsigned_8) return Endpoint_Context_Words;

   --  Build xHCI 1.2 Section 6.4.1.3 Isoch TRB Control word (Type=5, SIA=1,
   --  IOC=1, ISP on IN, TBC/TLBPC=0 for single-TRB packet transfers).
   function Isoch_TRB_Control (Is_Input : Boolean) return Unsigned_32 is
     (Shift_Left (TRB_ISOCH, 10) or TRB_SIA or TRB_IOC or
      (if Is_Input then TRB_ISP else 0));

   --  True when an Isoch transfer completion code indicates a non-fatal
   --  service-interval slip (ring underrun/overrun) where software simply
   --  re-arms the ring without halting or resetting the endpoint.
   function Is_Ring_Slip (Code : Unsigned_32) return Boolean is
     (Code = COMP_RING_OVERRUN or else Code = COMP_RING_UNDERRUN);
end XHCI_Isoch;
