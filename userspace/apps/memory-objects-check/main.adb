------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Memory objects (IPC revision 2, S3a path 1), checked live (headless
--  --test memory-objects): Create's refusals, Describe, Close, the
--  per-process limit, what a 1 GiB object costs, and an exit that lands
--  while a Close is freeing a large object's frames. The kernel then says
--  it resumed that release and how many frames memory objects still hold
--  (the headless case requires 0, and no charge left on the account).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with System.Storage_Elements; use System.Storage_Elements;
with CuBit.Console_Route;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Handles;
with CuBit.Handles.Control;
with CuBit.Handles.Memory_Objects;
with Memory_Objects_Check_Support; use Memory_Objects_Check_Support;

procedure Main is
   package M renames CuBit.Handles.Memory_Objects;
   package MA renames M.ABI;
   use type MA.Outcome;
   LF : constant Character := ASCII.LF;
   Passed : Boolean := True;

   procedure Check (Condition : Boolean; Name : String) is
   begin
      debugPrint ("memory-objects-check: " & Name & (if Condition then " PASS" else " FAIL") & LF);
      Passed := Passed and Condition;
   end Check;

   function Low (W : Unsigned_64) return Unsigned_64 is (W and (2 ** MA.Half_Bits - 1));
   function High (W : Unsigned_64) return Unsigned_64 is (Shift_Right (W, MA.Half_Bits));

   Self : constant CuBit.Handles.Process := M.Own_Process;
   A, B : M.Memory;
   D : M.Description;
   O : MA.Outcome;

   --  A two-level object (a directory of leaf pages), and the kill test's.
   Two_Level_Pages : constant := MA.Index_Entries + 1;
   Kill_Pages      : constant := 65_536;
   --  How long the exiter waits after the main thread says it is closing:
   --  well inside a Close of Kill_Pages frames (milliseconds).
   Exit_After_Us   : constant := 500;
   Few             : constant := 4;
   Made : array (1 .. MA.Per_Process_Objects) of M.Memory := [others => M.No_Memory];
   All_Made : Boolean := True;
   Started, Took : Unsigned_64;
begin
   CuBit.Console_Route.Route_Named ("logstore");

   --  Create and Describe.
   Check (M.Create (Self, Few, True, A) = MA.Done and then M.Valid (A), "create a writable object");
   O := M.Describe (A, MA.Handle_View, D);
   Check (O = MA.Done and then Low (D.Value) = Few and then High (D.Value) = 0
          and then D.Mapping = 0
          and then (D.Flags and (MA.Describe_Read or MA.Describe_Write or MA.Describe_Revoke
                                 or MA.Describe_Current or MA.Describe_Creator_Live))
                   = (MA.Describe_Read or MA.Describe_Write or MA.Describe_Revoke
                      or MA.Describe_Current or MA.Describe_Creator_Live)
          and then (D.Flags and (MA.Describe_Execute or MA.Describe_Grant or MA.Describe_Sealed)) = 0
          and then (D.Flags and MA.State_Mask) / 2 ** MA.State_Shift
                   = Unsigned_64 (MA.Object_State'Enum_Rep (MA.Live)),
          "Describe: its pages, rights, current, Live, creator alive");
   O := M.Describe (A, MA.Counts_View, D);
   Check (O = MA.Done and then Low (D.Value) = 1 and then High (D.Value) = 1
          and then D.Mapping = 0 and then D.Flags = 0,
          "Describe: one handle, one writer, nothing adopted or mapped");
   O := M.Describe (A, 0, D);
   Check (O = MA.Malformed, "Describe with no view is malformed");

   --  Refusals.
   Check (M.Create (Self, Few, False, B) = MA.Done
          and then M.Describe (B, MA.Counts_View, D) = MA.Done and then High (D.Value) = 0,
          "a read-only root counts no writer");
   Check (M.Close (B), "close it");

   --  Every frame of a two-level object comes back at its close, and
   --  multi-chunk (2+ MiB) Map/write/read/Unmap works end-to-end.
   Check (M.Create (Self, Two_Level_Pages, True, B) = MA.Done
          and then M.Describe (B, MA.Handle_View, D) = MA.Done
          and then Low (D.Value) = Two_Level_Pages,
          "create a two-level object");
   declare
      Addr : System.Address;
   begin
      Check (M.Map (B, True, Addr) = MA.Done and then System."/=" (Addr, System.Null_Address),
             "map two-level object (2 chunks)");
      if System."/=" (Addr, System.Null_Address) then
         declare
            First_Word : Unsigned_64 with Import, Address => Addr;
            Last_Word  : Unsigned_64 with Import,
              Address => Addr + Storage_Offset ((Two_Level_Pages - 1) * MA.Page_Bytes);
         begin
            Check (First_Word = 0 and then Last_Word = 0, "mapped frames are zero-filled");
            First_Word := 16#CAFE_BABE_1234_5678#;
            Last_Word := 16#DEAD_BEEF_8765_4321#;
            Check (First_Word = 16#CAFE_BABE_1234_5678#
                   and then Last_Word = 16#DEAD_BEEF_8765_4321#,
                   "write and read first and last page across chunk boundary");
         end;
         O := M.Describe (B, MA.Handle_View, D);
         Check (O = MA.Done and then D.Mapping = Unsigned_64 (To_Integer (Addr))
                and then (D.Flags and MA.Mapping_Mode_Mask) / 2 ** MA.Mapping_Mode_Shift = MA.Map_Read_Write
                and then (D.Flags and MA.Mapping_Phase_Mask) / 2 ** MA.Mapping_Phase_Shift
                         = Unsigned_64 (MA.Mapping_Phase'Enum_Rep (MA.Live)),
                "Describe shows mapped VA, RW mode, Live phase");
         Check (M.Map (B, True, Addr) = MA.Already_Mapped, "second map refused Already_Mapped");
         Check (M.Unmap (B) = MA.Done, "unmap two-level object");
         Check (M.Unmap (B) = MA.Not_Mapped, "second unmap refused Not_Mapped");
      end if;
   end;
   Check (M.Close (B), "close the two-level object");

   --  Path 2 & 3: Map/Unmap rights, Close while mapped, Grant/Derive copy,
   --  Adopt/Unadopt, and Revoke (re-stamping root and invalidating copy).
   declare
      Root, Copy_RO : M.Memory;
      Addr, Addr2 : System.Address;
      Derived : CuBit.Handles.Control.Derive_Result;
   begin
      Check (M.Create (Self, Few, True, Root, Grant => True) = MA.Done and then M.Valid (Root),
             "create grantable RW memory object");
      Check (M.Map (Root, True, Addr) = MA.Done and then System."/=" (Addr, System.Null_Address),
             "map grantable object RW");
      if System."/=" (Addr, System.Null_Address) then
         declare
            Slot : Unsigned_64 with Import, Address => Addr;
         begin
            Slot := 16#A5A5_5A5A_1122_3344#;
         end;
      end if;
      --  Derive a read-only copy of Root.
      Derived := CuBit.Handles.Control.Derive_Handle
        (M.Copy (Root, CuBit.Handles.Read_Only));
      Check (Derived.Derived, "derive read-only copy of memory object");
      if Derived.Derived then
         Copy_RO := M.From_Word (Derived.Word);
         O := M.Describe (Root, MA.Counts_View, D);
         Check (O = MA.Done and then Low (D.Value) = 2 and then High (D.Value) = 1,
                "counts: 2 handles, 1 writer after RO copy");
         Check (M.Map (Copy_RO, True, Addr2) = MA.Rights_Refused,
                "RO copy cannot map writable");
         Check (M.Map (Copy_RO, False, Addr2) = MA.Already_Mapped,
                "same process cannot map object twice");
         --  Adopt / Unadopt on the copy.
         Check (M.Adopt (Copy_RO) = MA.Done, "adopt copy");
         Check (M.Adopt (Copy_RO) = MA.Already_Adopted, "double adopt refused");
         O := M.Describe (Copy_RO, MA.Handle_View, D);
         Check (O = MA.Done and then High (D.Value) = Few, "Describe reports adopted pages");
         O := M.Describe (Root, MA.Counts_View, D);
         Check (O = MA.Done and then Low (D.Mapping) = 1, "Counts reports 1 adopter");
         Check (M.Unadopt (Copy_RO) = MA.Done, "unadopt copy");
         Check (M.Unadopt (Copy_RO) = MA.Not_Adopted, "double unadopt refused");
         --  Revoke on copy is refused (no RIGHT_REVOKE); Revoke on root succeeds!
         Check (M.Revoke (Copy_RO) = MA.Rights_Refused, "copy cannot revoke");
         Check (M.Revoke (Root) = MA.Done, "root revokes copies");
         O := M.Describe (Root, MA.Handle_View, D);
         Check (O = MA.Done and then (D.Flags and MA.Describe_Current) /= 0,
                "root remains current after revoke");
         O := M.Describe (Copy_RO, MA.Handle_View, D);
         Check (O = MA.Done and then (D.Flags and MA.Describe_Current) = 0,
                "revoked copy is stale");
         Check (M.Map (Copy_RO, False, Addr2) = MA.Ended, "stale copy cannot map");
         --  Root's own mapping is still live with its original data!
         if System."/=" (Addr, System.Null_Address) then
            declare
               Slot : Unsigned_64 with Import, Address => Addr;
            begin
               Check (Slot = 16#A5A5_5A5A_1122_3344#, "root mapping survives revoke intact");
            end;
         end if;
         Check (M.Close (Copy_RO), "close stale copy");
      end if;
      --  Close Root WHILE MAPPED (auto-unmap + frame release!).
      Check (M.Close (Root), "close root while mapped");
   end;

   Check (M.Close (A), "close the first object");
   Check (not M.Close (A), "a closed handle closes once");

   --  The per-process limit (accounting for any CAP_MEMORY channel already
   --  opened by Console_Route to logstore).
   declare
      Made_Count : Natural := 0;
      Limit_Hit  : Boolean := False;
      Closed_All : Boolean := True;
   begin
      for I in Made'Range loop
         O := M.Create (Self, 1, True, Made (I));
         if O = MA.Done then
            Made_Count := I;
         else
            Limit_Hit := (O = MA.Too_Many);
            exit;
         end if;
      end loop;
      if not Limit_Hit then
         Limit_Hit := (M.Create (Self, 1, True, B) = MA.Too_Many);
      end if;
      Check (Made_Count >= MA.Per_Process_Objects - 4,
             "create up to per-process limit (" & Made_Count'Image & ")");
      Check (Limit_Hit, "one more is Too_Many");
      for I in 1 .. Made_Count loop
         Closed_All := Closed_All and M.Close (Made (I));
      end loop;
      Check (Closed_All, "close them all");
   end;
   Check (M.Create (Self, 1, True, B) = MA.Done and then M.Close (B),
          "after the closes there is room again");

   --  What 1 GiB costs: Create zeroes and charges every frame, Close frees
   --  them (both preemptible: an interrupt window every 50 us).
   Started := Now_Us;
   O := M.Create (Self, MA.Maximum_Pages, True, B);
   Took := Now_Us - Started;
   debugPrint ("TIMING: memory-object-create-1GiB us=" & Took'Image & " outcome="
               & O'Image & LF);
   if O = MA.Done then
      Started := Now_Us;
      Check (M.Close (B), "close the 1 GiB object");
      Took := Now_Us - Started;
      debugPrint ("TIMING: memory-object-close-1GiB us=" & Took'Image & LF);
   else
      Check (O = MA.Quota or else O = MA.No_Memory, "a 1 GiB object, or Quota or No_Memory");
   end if;

   --  Leave one mapped object open at exit to exercise W12 step 2m takeover.
   declare
      Exit_Map : M.Memory;
      Exit_Addr : System.Address;
   begin
      Check (M.Create (Self, Few, True, Exit_Map) = MA.Done
             and then M.Map (Exit_Map, True, Exit_Addr) = MA.Done,
             "create and map object left open for exit step 2m");
   end;

   --  The exit lands mid-Close: the kernel resumes the release.
   Check (M.Create (Self, Kill_Pages, True, B) = MA.Done, "create the object to close mid-exit");
   Check (Spawn (Exit_Mid_Close'Access, Exit_After_Us), "start the exiter");
   debugPrint ("memory-objects-check: " & (if Passed then "ALL PASS" else "FAILED") & LF);
   debugPrint ("memory-objects-check: closing; the process ends mid-close" & LF);
   Closing := True;
   if M.Close (B) then
      --  The exit came after the Close: nothing was in flight.
      debugPrint ("memory-objects-check: the close finished first" & LF);
   end if;
   loop
      null;
   end loop;
end Main;
