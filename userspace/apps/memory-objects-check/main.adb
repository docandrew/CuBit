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
with CuBit.Console_Route;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Handles;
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

   --  Every frame of a two-level object comes back at its close.
   Check (M.Create (Self, Two_Level_Pages, True, B) = MA.Done
          and then M.Describe (B, MA.Handle_View, D) = MA.Done
          and then Low (D.Value) = Two_Level_Pages,
          "create a two-level object");
   Check (M.Close (B), "close the two-level object");
   Check (M.Close (A), "close the first object");
   Check (not M.Close (A), "a closed handle closes once");

   --  The per-process limit.
   for I in Made'Range loop
      All_Made := All_Made and then M.Create (Self, 1, True, Made (I)) = MA.Done;
   end loop;
   Check (All_Made, "create" & MA.Per_Process_Objects'Image & " objects");
   Check (M.Create (Self, 1, True, B) = MA.Too_Many, "one more is Too_Many");
   for I in Made'Range loop
      All_Made := All_Made and then M.Close (Made (I));
   end loop;
   Check (All_Made, "close them all");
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
