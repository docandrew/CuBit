with System;
with System.Storage_Elements;
with Memory_Object_ABI;
with CuBit.Handles.Memory_Objects;

package body Native_GPU_Memory is
   package MO renames CuBit.Handles.Memory_Objects;
   package MA renames Memory_Object_ABI;
   use type MA.Outcome;

   function Acquire
     (Endpoint : Native_GPU_Calls.C_Endpoint; Reference, Offset, Bytes, Writable : Unsigned_64;
      Output : access Unsigned_64) return Unsigned_32
   is
      Mem : constant MO.Memory := MO.From_Word (Reference);
      Address : System.Address;
      Pages : Unsigned_64;
   begin
      if Output = null then return 1; end if;
      Output.all := 0;
      if not Native_GPU_Calls.Present (Endpoint) or else
         not MO.Valid (Mem) or else Writable > 1 or else
         Bytes = 0 or else Bytes - 1 > Unsigned_64'Last - Offset
      then
         return 1;
      end if;
      Pages := MO.Page_Count_Of (Mem);
      if Pages = 0 or else Offset > Pages * MA.Page_Bytes or else
         Bytes > Pages * MA.Page_Bytes - Offset
      then
         return 1;
      end if;
      if MO.Map (Mem, Writable = 1, Address) /= MA.Done then
         return 1;
      end if;
      Output.all := Unsigned_64 (System.Storage_Elements.To_Integer (Address)) + Offset;
      return 0;
   end Acquire;

   function Return_Borrow (Reference : Unsigned_64) return Unsigned_32 is
      Mem : constant MO.Memory := MO.From_Word (Reference);
      Unmapped : MA.Outcome;
      Closed : Boolean;
   begin
      if not MO.Valid (Mem) then return 1; end if;
      Unmapped := MO.Unmap (Mem);
      Closed := MO.Close (Mem);
      if (Unmapped /= MA.Done and then Unmapped /= MA.Not_Mapped and then Unmapped /= MA.Ended)
        or else not Closed
      then
         return 1;
      end if;
      return 0;
   end Return_Borrow;
end Native_GPU_Memory;
