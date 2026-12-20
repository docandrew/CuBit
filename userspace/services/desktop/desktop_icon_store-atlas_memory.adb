with System;
with Desktop_Heap_Objects;
package body Desktop_Icon_Store.Atlas_Memory with SPARK_Mode => Off,
  Refined_State => (Block => Pixels)
is
   use type System.Address;
   type Pixel_Array is array (Atlas_Index) of Interfaces.Unsigned_32;
   package Heap is new Desktop_Heap_Objects (Pixel_Array);
   use type Heap.Reference;

   Pixels : Heap.Reference := null;

   function Reserved return Boolean is (Pixels /= null);

   procedure Reserve (Done : out Boolean) is
      Where : System.Address;
   begin
      if Pixels = null then
         Where := Heap.Allocate (Pixel_Array'Max_Size_In_Storage_Elements);
         if Where /= System.Null_Address then
            Pixels := Heap.To_Reference (Where);
            for Index in Atlas_Index loop
               Pixels (Index) := 0;
            end loop;
         end if;
      end if;
      Done := Pixels /= null;
   end Reserve;

   procedure Write (Index : Atlas_Index; Pixel : Interfaces.Unsigned_32) is
   begin
      if Pixels /= null then
         Pixels (Index) := Pixel;
      end if;
   end Write;

   function Read (Index : Atlas_Index) return Interfaces.Unsigned_32 is
     (if Pixels = null then 0 else Pixels (Index));
end Desktop_Icon_Store.Atlas_Memory;
