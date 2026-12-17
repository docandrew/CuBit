with Interfaces; use Interfaces;
with XHCI_Topology;
package USB_Hubs with SPARK_Mode is
   type Bytes is array (Positive range <>) of Unsigned_8;
   type Hub_Kind is (USB2_Hub, SuperSpeed_Hub);
   type Power_Mode is (Ganged, Individual, Always_On);
   type Descriptor is record
      Kind                  : Hub_Kind := USB2_Hub;
      Ports                 : Natural range 0 .. 255 := 0;
      Power                 : Power_Mode := Always_On;
      Power_Delay_MS        : Natural range 0 .. 510 := 0;
      TT_Think_Time         : Natural range 0 .. 3 := 0;
      Header_Decode_Latency : Unsigned_8 := 0;
      Hub_Delay_NS          : Unsigned_16 := 0;
      Device_Removable      : Unsigned_16 := 0;
   end record;
   type Decode_Result is (Decoded, Malformed, Unsupported);
   procedure Decode (Data : Bytes; Value : out Descriptor; Result : out Decode_Result)
     with Post =>
       (if Result = Decoded then Value.Ports > 0
        and then (if Value.Kind = SuperSpeed_Hub then
                    Value.Ports <= 15 and then Value.TT_Think_Time = 0));

   type Port_Action is
     (Disconnected, Power_Required, Overcurrent, Reset_Required,
      Warm_Reset_Required, Resetting, Ready, Invalid_Status);
   function Action
     (Status : Unsigned_16; Kind : Hub_Kind := USB2_Hub) return Port_Action;
   function Rate
     (Status : Unsigned_16; Kind : Hub_Kind := USB2_Hub) return XHCI_Topology.Speed
     with Pre => Action (Status, Kind) = Ready;

   --  Relevant wPortChange bits (USB 2.0 Table 11-22 / USB 3.2 Table 10-11).
   function Change_Mask (Kind : Hub_Kind) return Unsigned_16 is
     (if Kind = SuperSpeed_Hub then 16#00F9# else 16#001F#);

   --  Pop the lowest set change bit for Kind and return its CLEAR_FEATURE
   --  selector (USB 2.0 Table 11-17 / USB 3.2 Table 10-16).
   procedure Next_Change_Feature
     (Change  : in out Unsigned_16;
      Kind    : Hub_Kind;
      Feature : out Unsigned_16;
      Found   : out Boolean)
     with Post =>
       (if Found then
          (Change and Change_Mask (Kind)) < (Change'Old and Change_Mask (Kind))
        else
          (Change and Change_Mask (Kind)) = 0);
end USB_Hubs;
