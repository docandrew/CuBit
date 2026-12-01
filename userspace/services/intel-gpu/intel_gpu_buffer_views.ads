with Interfaces; use Interfaces;
with CuBit.Handles;
with CuBit.Handles.Memory_Objects;
with Intel_GPU_Buffer_Handles;
with Intel_GPU_Buffer_Reply;

package Intel_GPU_Buffer_Views is
   -- Serialized by the service owner. One view object per CAP_MEMORY lifetime;
   -- no retry after creation failure, copying, address reuse or backing free.
   type View is limited private;
   type View_State is (Empty, Shared, Retiring, Retired, Failed);
   function State (Object : View) return View_State;
   function Wire_Reference (Object : View) return Unsigned_64;
   function Derivation (Object : View) return CuBit.Handles.Derivation;
   generic
      with function Completed_Backing return Intel_GPU_Buffer_Reply.Backing;
   procedure Share_Completed
     (Object : in out View; Recipient : CuBit.Handles.Reply;
      Identity : Unsigned_64);
   procedure Share
     (Object : in out View; Buffers : in out Intel_GPU_Buffer_Handles.Registry;
      Session : Intel_GPU_Buffer_Handles.Session_ID;
      ID : Intel_GPU_Buffer_Handles.Handle;
      Recipient : CuBit.Handles.Reply;
      Identity : Unsigned_64;
      Offset, Bytes : Unsigned_64; Writable : Boolean;
      Presentation : Boolean := False);
   procedure Share_Retained
     (Object : in out View; Buffers : in out Intel_GPU_Buffer_Handles.Registry;
      Source : Intel_GPU_Buffer_Handles.Retained_Reference;
      Recipient : CuBit.Handles.Reply; Identity : Unsigned_64;
      Offset, Bytes : Unsigned_64);
   procedure Retire (Object : in out View);
   procedure Poll_Retirement (Object : in out View);
   procedure Retire
     (Object : in out View; Buffers : in out Intel_GPU_Buffer_Handles.Registry);
   procedure Poll_Retirement
     (Object : in out View; Buffers : in out Intel_GPU_Buffer_Handles.Registry);
   procedure Recycle (Object : in out View; Accepted : out Boolean);
private
   type View is limited record
      Current : View_State := Empty;
      Mem : CuBit.Handles.Memory_Objects.Memory := CuBit.Handles.Memory_Objects.No_Memory;
      Writable : Boolean := False;
      Presentation : Boolean := False;
      Backing_Reference : Intel_GPU_Buffer_Handles.Retained_Reference;
      Pinned : Boolean := False;
   end record;
end Intel_GPU_Buffer_Views;
