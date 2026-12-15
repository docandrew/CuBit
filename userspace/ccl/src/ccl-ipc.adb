pragma Ada_2022;

package body CCL.IPC with
   SPARK_Mode => On
is
   function Make_Endpoint_Name (Text : String) return Endpoint_Name is
      Result : Endpoint_Name;
   begin
      if Text'Length > 0 then
         Result.Length := Text'Length;
         Result.Data (1 .. Text'Length) := Text;
      end if;
      return Result;
   end Make_Endpoint_Name;

   function To_Stream_Policy
     (Port : Port_Contract) return CuBit.Protocols.Stream_Policies.Policy
   is
      Budget_Bytes : constant Unsigned_64 := Unsigned_64 (Port.Pages) * 4_096;
      Raw_Slots    : constant Unsigned_64 :=
        Budget_Bytes / Unsigned_64 (Port.Element_Wire_Size);
      Slot_Total   : constant Unsigned_32 :=
        (if Raw_Slots = 0 then 1
         elsif Raw_Slots > 1_024 then 1_024
         else Unsigned_32 (Raw_Slots));
      Sizing       : constant CuBit.Protocols.Wire_Size_Kind :=
        (if Port.Mode = Realtime then CuBit.Protocols.Fixed_Size
         else CuBit.Protocols.Bounded_Size);
   begin
      return
        (Element =>
           (Identity  => Schema_Id_Of (Port.Element_Schema),
            Version   => 1,
            Sizing    => Sizing,
            Wire_Size => Port.Element_Wire_Size),
         Delivery => Delivery_Of (Port.Mode),
         Capacity =>
           (Slots             => Slot_Total,
            Maximum_In_Flight => Slot_Total,
            Payload_Bytes     => Budget_Bytes),
         Normal_Close =>
           (if Port.Mode = Lossless then CuBit.Protocols.Stream_Policies.Drain_Accepted
            else CuBit.Protocols.Stream_Policies.Discard_Pending_With_Report));
   end To_Stream_Policy;
end CCL.IPC;
