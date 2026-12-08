with System.Storage_Elements;
with Memory_Object_ABI;
with Intel_GPU_Buffer_Reply;

package body Intel_GPU_Buffer_Views is
   package MO renames CuBit.Handles.Memory_Objects;
   package MA renames Memory_Object_ABI;
   use type MA.Outcome;

   function State (Object : View) return View_State is (Object.Current);

   function Wire_Reference (Object : View) return Unsigned_64 is
     (if Object.Current = Shared and then MO.Valid (Object.Mem) then
         MO.Word_Of (Object.Mem) else 0);

   function Derivation (Object : View) return CuBit.Handles.Derivation is
      Kept : CuBit.Handles.Rights;
   begin
      if Object.Current /= Shared or else not MO.Valid (Object.Mem) then
         return MO.Copy (MO.No_Memory, CuBit.Handles.Read_Only);
      end if;
      if Object.Presentation then
         Kept := (Read => True, Grant => True, others => False);
      elsif Object.Writable then
         Kept := CuBit.Handles.Read_Write;
      else
         Kept := CuBit.Handles.Read_Only;
      end if;
      return MO.Copy (Object.Mem, Kept);
   end Derivation;

   procedure Share_Backing
     (Object : in out View; Backing : Intel_GPU_Buffer_Reply.Backing;
      Recipient : CuBit.Handles.Reply;
      Identity : Unsigned_64;
      Offset, Bytes : Unsigned_64; Writable : Boolean;
      Attempted : out Boolean;
      Presentation : Boolean := False)
   is
      Pages : Unsigned_64;
      Result : MA.Outcome;
   begin
      Attempted := False;
      if Object.Current /= Empty then return; end if;
      Object.Current := Failed;
      if (Presentation and Writable) or else not Intel_GPU_Buffer_Reply.Valid (Backing) or else Bytes = 0 or else
         (Offset mod 4096) /= 0 or else (Bytes mod 4096) /= 0 or else
         Offset > Backing.Bytes or else Bytes > Backing.Bytes - Offset
      then
         return;
      end if;
      if Identity = 0 or else not CuBit.Handles.Valid (Recipient) then
         return;
      end if;
      Pages := Bytes / 4096;
      if Pages = 0 or else Pages > MA.Maximum_Pages then
         return;
      end if;
      Attempted := True;
      Result := MO.Wrap_Owned
        (MO.Own_Process,
         System.Storage_Elements.To_Address
           (System.Storage_Elements.Integer_Address (Backing.CPU_Address + Offset)),
         MA.Page_Count (Pages),
         Writable => Writable,
         Item => Object.Mem,
         Grant => True);
      if Result = MA.Done and then MO.Valid (Object.Mem) then
         Object.Writable := Writable;
         Object.Presentation := Presentation;
         Object.Current := Shared;
      end if;
   end Share_Backing;

   procedure Share_Pinned
     (Object : in out View; Buffers : in out Intel_GPU_Buffer_Handles.Registry;
      Recipient : CuBit.Handles.Reply; Identity : Unsigned_64;
      Offset, Bytes : Unsigned_64; Writable, Presentation : Boolean) is
      Attempted, Returned : Boolean;
   begin
      Share_Backing (Object, Intel_GPU_Buffer_Handles.Referenced_Backing
        (Buffers, Object.Backing_Reference), Recipient, Identity, Offset, Bytes,
        Writable, Attempted, Presentation);
      if not Attempted then
         Intel_GPU_Buffer_Handles.Return_Reference
           (Buffers, Object.Backing_Reference, True, Returned);
         if Returned then
            Object.Pinned := False;
            Object.Current := Retired;
         end if;
      end if;
   end Share_Pinned;

   procedure Share
     (Object : in out View; Buffers : in out Intel_GPU_Buffer_Handles.Registry;
      Session : Intel_GPU_Buffer_Handles.Session_ID;
      ID : Intel_GPU_Buffer_Handles.Handle;
      Recipient : CuBit.Handles.Reply; Identity : Unsigned_64;
      Offset, Bytes : Unsigned_64; Writable : Boolean;
      Presentation : Boolean := False) is
   begin
      if Object.Current /= Empty then return; end if;
      if Writable and then Intel_GPU_Buffer_Handles.Writes_Excluded
        (Buffers, Session, ID)
      then Object.Current := Retired; return; end if;
      Intel_GPU_Buffer_Handles.Retain_Backing
        (Buffers, Session, ID, Object.Backing_Reference, Object.Pinned);
      if not Object.Pinned then Object.Current := Failed; return; end if;
      Share_Pinned (Object, Buffers, Recipient, Identity, Offset, Bytes,
                    Writable, Presentation);
   end Share;

   procedure Share_Retained
     (Object : in out View; Buffers : in out Intel_GPU_Buffer_Handles.Registry;
      Source : Intel_GPU_Buffer_Handles.Retained_Reference;
      Recipient : CuBit.Handles.Reply; Identity : Unsigned_64;
      Offset, Bytes : Unsigned_64) is
   begin
      if Object.Current /= Empty then return; end if;
      Intel_GPU_Buffer_Handles.Retain_Referenced_Backing
        (Buffers, Source, Object.Backing_Reference, Object.Pinned);
      if not Object.Pinned then Object.Current := Failed; return; end if;
      Share_Pinned (Object, Buffers, Recipient, Identity, Offset, Bytes,
                    Writable => False, Presentation => False);
   end Share_Retained;

   procedure Share_Completed
     (Object : in out View; Recipient : CuBit.Handles.Reply;
      Identity : Unsigned_64) is
      Before, After : Intel_GPU_Buffer_Reply.Backing;
      Attempted : Boolean;
   begin
      if Object.Current /= Empty then return; end if;
      Before := Completed_Backing;
      if not Intel_GPU_Buffer_Reply.Valid (Before) then
         Object.Current := Failed; return;
      end if;
      Share_Backing (Object, Before, Recipient, Identity, 0, Before.Bytes,
        Writable => False, Attempted => Attempted, Presentation => True);
      if Object.Current /= Shared then return; end if;
      After := Completed_Backing;
      if not Intel_GPU_Buffer_Reply.Valid (After) or else
        not Intel_GPU_Buffer_Reply.Same_Arena (Before, After) or else
        Before.CPU_Address /= After.CPU_Address or else Before.Bytes /= After.Bytes
      then Retire (Object); end if;
   end Share_Completed;

   function Mappings_Cleared (Object : View) return Boolean is
      Desc : MO.Description;
   begin
      if not MO.Valid (Object.Mem) then
         return True;
      end if;
      if MO.Describe (Object.Mem, MA.Counts_View, Desc) /= MA.Done then
         return False;
      end if;
      --  Counts_View puts Attached in Mapping_Word's high half (Value_Word's
      --  high half is Writers, which stays >= 1 for this root handle when
      --  Writable is True).
      return MA.Attached_Count (Desc.Mapping) = 0;
   end Mappings_Cleared;

   procedure Close_Object (Object : in out View) is
      Ignored : Boolean;
   begin
      if MO.Valid (Object.Mem) then
         Ignored := MO.Close (Object.Mem);
         Object.Mem := MO.No_Memory;
      end if;
   end Close_Object;

   procedure Poll_Retirement (Object : in out View) is
   begin
      if Object.Current = Retiring and then not Object.Pinned and then
         Mappings_Cleared (Object)
      then
         Close_Object (Object);
         Object.Current := Retired;
      end if;
   end Poll_Retirement;

   procedure Poll_Retirement
     (Object : in out View; Buffers : in out Intel_GPU_Buffer_Handles.Registry)
   is
      Accepted : Boolean;
   begin
      if Object.Current = Retiring and then Object.Pinned and then
        Mappings_Cleared (Object)
      then
         Close_Object (Object);
         Intel_GPU_Buffer_Handles.Return_Reference
           (Buffers, Object.Backing_Reference, References_Retired => True,
            Accepted => Accepted);
         if not Accepted then
            Object.Current := Failed;
            return;
         end if;
         Object.Pinned := False;
         Object.Current := Retired;
      else
         Poll_Retirement (Object);
      end if;
   end Poll_Retirement;

   procedure Recycle (Object : in out View; Accepted : out Boolean) is
   begin
      Accepted := Object.Current = Retired and then not Object.Pinned;
      if Accepted then
         Close_Object (Object);
         Object.Writable := False;
         Object.Presentation := False;
         Object.Current := Empty;
      end if;
   end Recycle;

   procedure Retire (Object : in out View) is
      Result : MA.Outcome;
   begin
      if Object.Current = Shared then
         Object.Current := Retiring;
         if MO.Valid (Object.Mem) then
            Result := MO.Revoke (Object.Mem);
            if Result /= MA.Done and then Result /= MA.Ended then
               Object.Current := Failed;
               return;
            end if;
         end if;
      end if;
      Poll_Retirement (Object);
   end Retire;

   procedure Retire
     (Object : in out View; Buffers : in out Intel_GPU_Buffer_Handles.Registry) is
   begin
      Retire (Object);
      Poll_Retirement (Object, Buffers);
   end Retire;
end Intel_GPU_Buffer_Views;
