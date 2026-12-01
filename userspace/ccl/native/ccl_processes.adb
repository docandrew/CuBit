with CuBit.Messages;
with CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Process_Observer;
with CCL_Native_Bindings;
with CuBit.Monotonic;

--  proc.list on CuBit: procmgr's process-observer role.
package body CCL_Processes is
   use Interfaces;
   package PO renames CuBit.Process_Observer;
   package HIPC renames CuBit.Handles.IPC;
   package MO renames CuBit.Handles.Memory_Objects;
   use type MO.ABI.Outcome;
   FRAME_BYTES : constant := 4_096;
   --  The kernel's INVALID state, never listed.
   STATE_OFFSET : constant := 1;
   --  Reply words: records written, processes in total.
   WRITTEN_WORD : constant := 1;
   TOTAL_WORD : constant := 2;
   Page : array (0 .. PO.Page_Bytes - 1) of Unsigned_8 := [others => 0]
     with Alignment => PO.Page_Bytes;

   function U16 (At_Byte : Natural) return Unsigned_16 is
     (Unsigned_16 (Page (At_Byte)) or Shift_Left (Unsigned_16 (Page (At_Byte + 1)), 8));
   function U32 (At_Byte : Natural) return Unsigned_32 is
     (Unsigned_32 (U16 (At_Byte)) or Shift_Left (Unsigned_32 (U16 (At_Byte + 2)), 16));
   function U64 (At_Byte : Natural) return Unsigned_64 is
     (Unsigned_64 (U32 (At_Byte)) or Shift_Left (Unsigned_64 (U32 (At_Byte + 4)), 32));

   procedure Each (Seen, Total : out Natural; Result : out Result_Kind) is
      Now : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      --  The position of the next page's first record.
      First : Natural := 0;
      Written : Natural;
   begin
      Seen := 0;
      Total := 0;
      Result := Unavailable;
      loop
         declare
            Loan_Mem : MO.Memory := MO.No_Memory;
            Wrap_Res : MO.ABI.Outcome;
            Request : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
            Call_Res : HIPC.Call_Result;
            Reply_Tag : CuBit.Messages.MessageTag;
            Closed : Boolean;
            pragma Unreferenced (Closed);
         begin
            if not CuBit.Handles.Valid (CCL_Native_Bindings.Process_Observer) then
               Result := Not_Granted;
               return;
            end if;
            Wrap_Res := MO.Wrap_Owned
              (MO.Own_Process, Page'Address, 1, True, Loan_Mem, Grant => True);
            if Wrap_Res /= MO.ABI.Done or else not MO.Valid (Loan_Mem) then
               Result := Unavailable;
               return;
            end if;
            Request.tag := (label => PO.List_Label, length => PO.Paged_Request_Words, protocol => 0,
                            ipc => <>, reserved => 0);
            Request.words (0) := 1;
            Request.words (PO.First_Record_Word) := Unsigned_64 (First);
            Call_Res := HIPC.Call_With
              (CCL_Native_Bindings.Process_Observer, Request, CuBit.Messages.Wait_Forever,
               [1 => HIPC.Copied (MO.Copy (Loan_Mem, CuBit.Handles.Read_Write))], Capacity => 0);
            Reply_Tag := Call_Res.Tag;
            Wrap_Res := MO.Revoke (Loan_Mem);
            Closed := MO.Close (Loan_Mem);
            if Reply_Tag.label = Unsigned_32 (PO.Status'Enum_Rep (PO.Denied)) then
               Result := Not_Granted;
               return;
            elsif Reply_Tag.label /= Unsigned_32 (PO.Status'Enum_Rep (PO.OK)) then
               --  The first page: nothing listed; a later one: a part.
               Result := (if First = 0 then Unavailable else Listed_Part);
               return;
            end if;
            Total := Natural (Unsigned_64'Min (Request.words (TOTAL_WORD), Unsigned_64 (Natural'Last)));
            Written := Natural (Unsigned_64'Min (Request.words (WRITTEN_WORD), PO.Page_Records));
         end;
         for Index in 0 .. Written - 1 loop
            declare
               Base : constant Natural := Index * PO.Record_Bytes;
               State : constant Natural := Natural (Page (Base + PO.State_Offset));
               Name_Length : constant Natural :=
                 Natural'Min (Natural (Page (Base + PO.Name_Length_Offset)), PO.Name_Bytes);
               Identity_Length : constant Natural :=
                 Natural'Min (Natural (Page (Base + PO.Identity_Length_Offset)), MAXIMUM_IDENTITY);
               Started : constant Unsigned_64 := U64 (Base + PO.Started_Offset);
               Item : Listed;
            begin
               --  Every live process is listed: a kernel state this console
               --  does not know yet is Unknown, never a reason to drop it.
               if State >= STATE_OFFSET then
                  Item.Pid := Natural (U32 (Base + PO.Pid_Offset));
                  Item.Process := U64 (Base + PO.Pid_Offset);
                  Item.Name_Length := Name_Length;
                  for I in 1 .. Name_Length loop
                     Item.Name (I) := Character'Val (Page (Base + PO.Name_Offset + I - 1));
                  end loop;
                  Item.Identity_Length := Identity_Length;
                  for I in 1 .. Identity_Length loop
                     Item.Identity (I) := Character'Val (Page (Base + PO.Identity_Offset + I - 1));
                  end loop;
                  Item.State :=
                    (if State - STATE_OFFSET <= Processes.Kernel_Run_State'Pos (Processes.Kernel_Run_State'Last)
                     then Processes.Run_State'Val (State - STATE_OFFSET)
                     else Processes.Unknown);
                  Item.Memory := Unsigned_64 (U32 (Base + PO.Frames_Offset)) * FRAME_BYTES;
                  Item.Launcher := Natural (U32 (Base + PO.Launcher_Offset));
                  Item.Age_Ms := (if Started in 1 .. Now then Now - Started else 0);
                  Seen := Seen + 1;
                  Visit (Item);
               end if;
            end;
         end loop;
         First := First + Written;
         --  Done at the total; an empty page before it: the table shrank.
         exit when First >= Total or else Written = 0;
      end loop;
      Result := (if First >= Total then Listed_All else Listed_Part);
   end Each;
end CCL_Processes;
