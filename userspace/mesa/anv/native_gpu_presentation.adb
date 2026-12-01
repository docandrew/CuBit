with Native_GPU_Calls;
with Memory_Object_ABI;
with CuBit.Messages;
with CuBit.Handles;
with CuBit.Handles.Control;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Desktop_Protocol;
with CuBit.Desktop_Messages;

package body Native_GPU_Presentation is
   package M renames CuBit.Messages;
   package H renames CuBit.Handles;
   package HIPC renames CuBit.Handles.IPC;
   package MO renames CuBit.Handles.Memory_Objects;
   package MA renames Memory_Object_ABI;
   package D renames CuBit.Desktop_Protocol;

   function Forward
     (Desktop : Native_GPU_Calls.C_Endpoint; Parent, Offset, Bytes : Unsigned_64;
      Output : access Unsigned_64) return Unsigned_32 is
      Parent_Mem : constant MO.Memory := MO.From_Word (Parent);
      Pages : Unsigned_64;
      Derived : H.Control.Derive_Result;
   begin
      if Output = null then return 1; end if;
      Output.all := 0;
      if not Native_GPU_Calls.Present (Desktop) or else
        not MO.Valid (Parent_Mem) or else Offset /= 0 or else Bytes = 0 or else
        Bytes > D.Maximum_Buffer_Bytes or else Bytes mod 4096 /= 0
      then return 1; end if;
      Pages := MO.Page_Count_Of (Parent_Mem);
      if Pages = 0 or else Bytes > Pages * MA.Page_Bytes then return 1; end if;
      Derived := H.Control.Derive_Handle
        (MO.Copy (Parent_Mem, (Read => True, Grant => True, others => False)));
      if not Derived.Derived then return 1; end if;
      Output.all := Derived.Word;
      return 0;
   end Forward;

   function Attach_Linear
     (Desktop : Native_GPU_Calls.C_Endpoint; Surface, Child, Width, Height, Pitch : Unsigned_64)
      return Unsigned_32 is
      Child_Mem : constant MO.Memory := MO.From_Word (Child);
      Layout : D.Buffer_Layout;
      Msg : M.Message;
      Res : HIPC.Call_Result;
      Wire : D.Wire_Message;
      use type M.MessageTag;
      use type D.Wire_Message;
   begin
      if not Native_GPU_Calls.Present (Desktop) or else Surface = 0
        or else not MO.Valid (Child_Mem) or else Width not in 1 .. 65535
        or else Height not in 1 .. 65535 or else Pitch > Unsigned_64 (D.Buffer_Pitch'Last)
      then return 7; end if;
      Layout := (D.Positive_Extent (Width), D.Positive_Extent (Height), Natural (Pitch));
      if not D.Valid_Layout (Layout) then return 7; end if;
      Msg := CuBit.Desktop_Messages.From_Wire
        (D.Encode_Attachment ((D.Live_Surface_Name (Surface), 1, Layout)));
      Res := HIPC.Call_With
        (Native_GPU_Calls.Target_Of (Desktop), Msg,
         CuBit.Messages.Wait_Forever,
         [1 => HIPC.Copied (MO.Copy (Child_Mem, H.Read_Only))],
         Capacity => 0);
      if not Res.Answered or else Res.Tag /= Msg.tag then return 7; end if;
      Wire := CuBit.Desktop_Messages.To_Wire (Msg);
      for Status in D.Status_Code loop
         if Wire = D.Encode_Status (D.Attach_Buffer, Status) then
            return Unsigned_32 (Status'Enum_Rep);
         end if;
      end loop;
      return 7;
   end Attach_Linear;

   function Retire (Child : Unsigned_64) return Unsigned_32 is
      Child_Mem : constant MO.Memory := MO.From_Word (Child);
   begin
      if not MO.Valid (Child_Mem) then return 2; end if;
      return (if MO.Close (Child_Mem) then 0 else 2);
   end Retire;
end Native_GPU_Presentation;
