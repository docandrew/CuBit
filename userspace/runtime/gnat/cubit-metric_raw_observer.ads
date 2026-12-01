pragma Ada_2022;
with CuBit.Handles;
with Interfaces; use Interfaces;
with CuBit.Memory_Loans;
with CuBit.Metric_Protocol;
with CuBit.Process_IDs;
package CuBit.Metric_Raw_Observer with SPARK_Mode is
   package P renames CuBit.Metric_Protocol;
   --  Synchronous collector only. Serialize calls and bind it once;
   --  retain this object until Disconnect reports Done. Never use in rendering.
   type Observer is limited private;
   procedure Bind (Item : in out Observer; Target : CuBit.Handles.Endpoint);
   function Disabled (Item : Observer) return Boolean;
   function Incarnation (Item : Observer) return CuBit.Process_IDs.Process_ID;
   procedure Query (Item : in out Observer; Cursor : Unsigned_64;
      Page : out P.Raw_Page; Written : out P.Raw_Row_Count;
      Next, Gap, Dropped : out Unsigned_64; Result : out P.Status);
   procedure Disconnect (Item : in out Observer; Done : out Boolean);
private
   pragma SPARK_Mode (Off);
   type Observer is limited record
      Slot : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
      Buf : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
      Off : Boolean := False;
      Identity : CuBit.Process_IDs.Process_ID := CuBit.Process_IDs.No_Process;
   end record;
end CuBit.Metric_Raw_Observer;
