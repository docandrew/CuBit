pragma Ada_2022;
with System;
with Interfaces;
with Memory_Object_ABI;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with Config_Worker_Messages;
with CCL.Objects.Schemas;

package body Config_Worker_Receiver is
   package P renames Config_Worker_Protocol;
   package T renames Config_Schema_Protocol;
   package Wire renames Config_Worker_Messages;
   package HIPC renames CuBit.Handles.IPC;
   package MO renames CuBit.Handles.Memory_Objects;
   package MA renames Memory_Object_ABI;
   use type Interfaces.Unsigned_64;
   use type MA.Outcome;
   use type CCL.Objects.Schema_Key;
   function Needs_Recovery (Object : State) return Boolean is
     (Object.Failed_Transfer or Executor.Needs_Recovery (Object.Worker) or
      Type_Executor.Needs_Recovery (Object.Types));

   procedure Take_Offered_Memory
     (Sender    : CuBit.Messages.Process_ID;
      Min_Bytes : Interfaces.Unsigned_64;
      Mem       : out MO.Memory;
      OK        : out Boolean)
   is
      Rec      : constant HIPC.Received_Handles := HIPC.Take_Offered (Sender, 1);
      Accepted : HIPC.Accepted_Memory;
      Need_Pgs : constant Interfaces.Unsigned_64 :=
        (Min_Bytes + MA.Page_Bytes - 1) / MA.Page_Bytes;
      Ignore_C : HIPC.Close_Result;
      Ignore_B : Boolean;
      pragma Unreferenced (Ignore_C, Ignore_B);
   begin
      Mem := MO.No_Memory;
      OK := False;
      if Rec.Count /= 1 then
         return;
      end if;
      Accepted := HIPC.Accept_Memory (HIPC.Carried_At (Rec, 1));
      if not Accepted.OK then
         Ignore_C := HIPC.Close (HIPC.Carried_At (Rec, 1));
         return;
      end if;
      if MO.Page_Count_Of (Accepted.Value) < Need_Pgs then
         Ignore_B := MO.Close (Accepted.Value);
         return;
      end if;
      Mem := Accepted.Value;
      OK := True;
   end Take_Offered_Memory;

   procedure Handle
     (Object : in out State; Sender : CuBit.Messages.Process_ID;
      Request : CuBit.Messages.Message;
      Reply : out CuBit.Messages.Message)
   is
      Mem : MO.Memory := MO.No_Memory;
      Address : System.Address := System.Null_Address;
      Acquired, Accepted : Boolean;
      Owned_Request, Owned_Response : P.Frame;
      Contract : CCL.Objects.Binding;
      Found : Boolean := False;
      Ignore_B : Boolean;
      pragma Unreferenced (Ignore_B);
   begin
      Reply := Wire.Error (Wire.Denied);
      if not Authorized_Source (Sender, Request.authorityTag) then return; end if;
      Reply := Wire.Error (Wire.Unavailable);
      if Needs_Recovery (Object) then return; end if;
      Reply := Wire.Error (Wire.Invalid_Request);
      if Wire.Valid_Type_Request (Request) then
         Take_Offered_Memory (Sender, T.Frame_Bytes, Mem, Acquired);
         if not Acquired then return; end if;
         if MO.Map (Mem, Writable => False, Address => Address) /= MA.Done then
            Ignore_B := MO.Close (Mem);
            return;
         end if;
         declare
            Input, Output : T.Frame;
         begin
            declare
               Shared : T.Frame with Import, Volatile, Address => Address;
            begin
               Input := Shared;
            end;
            if MO.Unmap (Mem) /= MA.Done then
               Ignore_B := MO.Close (Mem);
               Object.Failed_Transfer := True;
               Reply := Wire.Error (Wire.Unavailable); return;
            end if;
            Type_Executor.Handle (Object.Types, Input, Output, Accepted);
            if not Accepted then
               Ignore_B := MO.Close (Mem);
               return;
            end if;
            Reply := Wire.Error (Wire.Unavailable);
            if MO.Map (Mem, Writable => True, Address => Address) /= MA.Done then
               Ignore_B := MO.Close (Mem);
               Object.Failed_Transfer := True; return;
            end if;
            declare
               Shared : T.Frame with Import, Volatile, Address => Address;
            begin
               Shared := Output;
            end;
            if not MO.Close (Mem) then Object.Failed_Transfer := True; return; end if;
         end;
         Reply := Wire.Type_Acknowledgment;
         return;
      end if;
      if Wire.Valid_Schema_Request (Request) then
         Take_Offered_Memory (Sender, CCL.Objects.Schemas.Native_Schema_Bytes, Mem, Acquired);
         if not Acquired then return; end if;
         if MO.Map (Mem, Writable => False, Address => Address) /= MA.Done then
            Ignore_B := MO.Close (Mem);
            return;
         end if;
         declare
            Owned_Schema : CCL.Objects.Schemas.Image;
         begin
            declare
               Shared : CCL.Objects.Schemas.Image with Import, Volatile, Address => Address;
            begin
               Owned_Schema := Shared;
            end;
            if not MO.Close (Mem) then
               Object.Failed_Transfer := True;
               Reply := Wire.Error (Wire.Unavailable); return;
            end if;
            CCL.Objects.Schemas.Read (Owned_Schema, Contract, Accepted);
         end;
         if not Accepted then return; end if;
         for Index in 1 .. Object.Schema_Count loop
            if CCL.Objects.Identity (Object.Schemas (Index)) = CCL.Objects.Identity (Contract) then
               --  Idempotent acknowledgment, never silently redefine a key.
               if CCL.Objects.Same_Schema (Object.Schemas (Index), Contract) then
                  Reply := Wire.Schema_Acknowledgment;
               end if;
               return;
            end if;
         end loop;
         if Object.Schema_Count = Maximum_Schemas then
            Reply := Wire.Error (Wire.Unavailable); return;
         end if;
         Object.Schema_Count := Object.Schema_Count + 1;
         Object.Schemas (Object.Schema_Count) := Contract;
         Reply := Wire.Schema_Acknowledgment;
         return;
      end if;
      if not Wire.Valid_Request (Request) then return; end if;
      Take_Offered_Memory (Sender, P.Frame_Bytes, Mem, Acquired);
      if not Acquired then return; end if;
      if MO.Map (Mem, Writable => False, Address => Address) /= MA.Done then
         Ignore_B := MO.Close (Mem);
         return;
      end if;
      declare
         Shared : P.Frame with Import, Volatile, Address => Address;
      begin
         Owned_Request := Shared;
      end;
      if MO.Unmap (Mem) /= MA.Done then
         Ignore_B := MO.Close (Mem);
         Object.Failed_Transfer := True;
         Reply := Wire.Error (Wire.Unavailable);
         return;
      end if;
      --  The request mapping is released before disk IO. Revoking the original
      --  memory object now prevents delivery, not an already accepted operation.
      --  No client memory can change the owned request while storage is blocked.
      for Index in 1 .. Object.Schema_Count loop
         if CCL.Objects.Identity (Object.Schemas (Index)) = Owned_Request.Value.Schema then
            Contract := Object.Schemas (Index); Found := True; exit;
         end if;
      end loop;
      if not Found then
         Ignore_B := MO.Close (Mem);
         return;
      end if;
      Executor.Handle (Object.Worker, Owned_Request, Contract, Owned_Response, Accepted);
      if not Accepted then
         Ignore_B := MO.Close (Mem);
         return;
      end if;
      Reply := Wire.Error (Wire.Unavailable);
      if MO.Map (Mem, Writable => True, Address => Address) /= MA.Done then
         Ignore_B := MO.Close (Mem);
         Object.Failed_Transfer := True; return;
      end if;
      declare
         Shared : P.Frame with Import, Volatile, Address => Address;
      begin
         Shared := Owned_Response;
      end;
      if not MO.Close (Mem) then Object.Failed_Transfer := True; return; end if;
      Reply := Wire.Acknowledgment;
   end Handle;
end Config_Worker_Receiver;
