pragma Ada_2022;
with System.Storage_Elements; use System.Storage_Elements;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Process_IDs;
with CuBit.Process_List;
with CuBit.Process_Observer;

package body CuBit.Process_Observer_Lists is
   package PO renames CuBit.Process_Observer;
   package PL renames CuBit.Process_List;
   package HIPC renames CuBit.Handles.IPC;
   package MO renames CuBit.Handles.Memory_Objects;
   use type MO.ABI.Outcome;

   --  The page procmgr fills (one at a time).
   Page : array (0 .. PO.Page_Bytes - 1) of Unsigned_8 := [others => 0]
     with Alignment => PO.Page_Bytes;

   --  Reply words: records written, processes in total.
   Written_Word : constant := 1;
   Total_Word   : constant := 2;

   function Little (Offset, Bytes : Natural) return Unsigned_64;
   function Little (Offset, Bytes : Natural) return Unsigned_64 is
      Value : Unsigned_64 := 0;
   begin
      for I in reverse 0 .. Bytes - 1 loop
         Value := Shift_Left (Value, 8) or Unsigned_64 (Page (Offset + I));
      end loop;
      return Value;
   end Little;

   function Read
     (Observer : CuBit.Handles.Endpoint; Into : System.Address; Bytes : Unsigned_64)
      return Unsigned_64
   is
      Capacity : constant Unsigned_64 := Bytes / PL.Entry_Bytes;
      Count : Unsigned_64 := 0;
      Written : Natural;
      Total : Unsigned_64;
   begin
      loop
         declare
            Loan_Mem : MO.Memory := MO.No_Memory;
            Wrap_Res : MO.ABI.Outcome;
            Request : Message := NULL_MESSAGE;
            Call_Res : HIPC.Call_Result;
            Reply_Tag : MessageTag;
            Closed : Boolean;
            pragma Unreferenced (Closed);
         begin
            Wrap_Res := MO.Wrap_Owned
              (MO.Own_Process, Page'Address, 1, True, Loan_Mem, Grant => True);
            if Wrap_Res /= MO.ABI.Done or else not MO.Valid (Loan_Mem) then
               return Unsigned_64'Last;
            end if;
            Request.tag := (label => PO.List_Label, length => PO.Paged_Request_Words,
                            protocol => 0, ipc => <>, reserved => 0);
            Request.words (0) := 1;
            Request.words (PO.First_Record_Word) := Count;
            Call_Res := HIPC.Call_With
              (Observer, Request, Wait_Forever,
               [1 => HIPC.Copied (MO.Copy (Loan_Mem, CuBit.Handles.Read_Write))], Capacity => 0);
            Reply_Tag := Call_Res.Tag;
            Wrap_Res := MO.Revoke (Loan_Mem);
            Closed := MO.Close (Loan_Mem);
            if Reply_Tag.label /= Unsigned_32 (PO.Status'Enum_Rep (PO.OK)) then
               return (if Count = 0 then Unsigned_64'Last else Count);
            end if;
            Written := Natural (Unsigned_64'Min (Request.words (Written_Word), PO.Page_Records));
            Total := Request.words (Total_Word);
         end;
         for Index in 0 .. Written - 1 loop
            exit when Count >= Capacity;
            declare
               Base : constant Natural := Index * PO.Record_Bytes;
               Name_Length : constant Natural :=
                 Natural'Min (Natural (Page (Base + PO.Name_Length_Offset)), PL.Name_Bytes);
               Item : PL.Process_Entry;
               Target : PL.Process_Entry
                 with Import, Address => Into + Storage_Offset (Count * PL.Entry_Bytes);
            begin
               Item.Identity := CuBit.Process_IDs.From_Word (Little (Base + PO.Pid_Offset, PO.Pid_Bytes));
               Item.State := Page (Base + PO.State_Offset);
               Item.CPU := Page (Base + PO.CPU_Offset);
               Item.Class := Page (Base + PO.Class_Offset);
               Item.Frames := Unsigned_32 (Little (Base + PO.Frames_Offset, 4));
               for I in 1 .. Name_Length loop
                  Item.Name (I) := Character'Val (Page (Base + PO.Name_Offset + I - 1));
               end loop;
               Target := Item;
               Count := Count + 1;
            end;
         end loop;
         exit when Written = 0 or else Count >= Total or else Count >= Capacity;
      end loop;
      return Count;
   end Read;

end CuBit.Process_Observer_Lists;
