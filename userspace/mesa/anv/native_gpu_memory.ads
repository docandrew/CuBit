with Interfaces; use Interfaces;
with Native_GPU_Calls;

package Native_GPU_Memory is
   --  The endpoint handle must remain open for the call. Reference is a
   --  CAP_MEMORY handle word received from intel-gpu's Map operation.
   --  Success (0) maps the memory object; Output receives the mapped VA.
   function Acquire
     (Endpoint : Native_GPU_Calls.C_Endpoint; Reference, Offset, Bytes, Writable : Unsigned_64;
      Output : access Unsigned_64) return Unsigned_32
     with Export, Convention => C, External_Name => "cubit_intel_acquire_view";

   --  Unmap and close a mapped CAP_MEMORY handle.
   function Return_Borrow (Reference : Unsigned_64) return Unsigned_32
     with Export, Convention => C, External_Name => "cubit_intel_return_view";
end Native_GPU_Memory;
