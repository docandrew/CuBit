------------------------------------------------------------------------------
--  Hosted tests for Memory_Objects (IPC revision 2, S3a): every transition's
--  outcomes, with contracts checked at run time (-gnata). The proof
--  (run.sh --prove) covers every input; these pin the scenarios the design
--  names and give the mutation gate (mutations.sh) a second net.
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Command_Line;
with Interfaces; use Interfaces;
with Capabilities; use Capabilities;
with Capability_Derivation;
with Memory_Objects; use Memory_Objects;
with Test_Memory_Tables; use Test_Memory_Tables;
with Test_In_Place; use Test_In_Place;
with Grant_Windows;
with Memory_Object_Windows;
with Memory_Object_ABI;

procedure Main is
   Checks, Failures : Natural := 0;

   procedure Check (Condition : Boolean; What : String) is
   begin
      Checks := Checks + 1;
      if not Condition then
         Failures := Failures + 1;
         Put_Line ("FAIL: " & What);
      end if;
   end Check;

   RW   : constant CapabilityRights := (RIGHT_READ | RIGHT_WRITE => True, others => False);
   RWXG : constant CapabilityRights :=
     (RIGHT_READ | RIGHT_WRITE | RIGHT_EXECUTE | RIGHT_GRANT | RIGHT_REVOKE => True);
   RO   : constant CapabilityRights := (RIGHT_READ => True, others => False);
   RX   : constant CapabilityRights := (RIGHT_READ | RIGHT_EXECUTE => True, others => False);
   -- A read-only root: Revoke, but no write.
   RR   : constant CapabilityRights := (RIGHT_READ | RIGHT_REVOKE => True, others => False);

   A : constant Holder_Id := 1;
   B : constant Holder_Id := 2;

   function Fresh (Rights : CapabilityRights := RW) return Object is
      O : Object;
      Made : Create_Result;
   begin
      Create (O, 1, 8, Rights, Made);
      Check (Made = Created, "created");
      return O;
   end Fresh;

   ---------------------------------------------------------------------------
   procedure Test_Life is
      O : Object := Fresh;
      R : Close_Result;
   begin
      Check (O.Handles = 1 and then O.Writers = 1 and then not Releasable (O), "create");
      declare
         Last : Object;
         Made : Create_Result;
      begin
         Create (Last, Generation_Limit - 1, 8, RW, Made);
         Check (Made = Created and then Last.State = Live, "the last generation with an End left");
         Create (Last, Generation_Limit, 8, RW, Made);
         Check (Made = Generation_Exhausted and then Last.State /= Live and then Last.Handles = 0,
                "a generation with no End left is refused (the slot retires)");
      end;
      Copy_Counted (O, 1, Writable => False);
      Check (O.Handles = 2 and then O.Writers = 1, "a current copy is counted");
      Copy_Counted (O, 9, Writable => True);
      Check (O.Handles = 2, "a stale copy is never counted");
      Close (O, 9, Writable => True, Adopted => False, Result => R);
      Check (not R.Counted and then O.Handles = 2, "a stale close changes nothing");
      Close (O, 1, Writable => False, Adopted => False, Result => R);
      Check (R.Counted and then not R.Release and then O.Handles = 1, "a close counts down");
      Close (O, 1, Writable => True, Adopted => False, Result => R);
      Check (R.Release and then O.Released, "the last reference releases the frames");
   end Test_Life;

   ---------------------------------------------------------------------------
   procedure Test_Adoption is
      O : Object := Fresh;
      R : Close_Result;
      Ad : Adopt_Result;
      Ended_Now : Boolean;
   begin
      Copy_Counted (O, 1, Writable => False);
      Adopt (O, 1, Already => False, Reserved => False, Result => Ad);
      Check (Ad = Not_Reserved and then O.Adopters = 0, "no reservation, no adoption");
      Adopt (O, 1, Already => False, Reserved => True, Result => Ad);
      Check (Ad = Adopted and then O.Adopters = 1, "adopted");
      Adopt (O, 1, Already => True, Reserved => True, Result => Ad);
      Check (Ad = Already_Adopted and then O.Adopters = 1, "an adopted capability adopts once");
      Adopt (O, 7, Already => False, Reserved => True, Result => Ad);
      Check (Ad = Stale, "a stale capability adopts nothing");
      Creator_Exit (O, Ended_Now);
      Check (not Ended_Now and then O.State = Live and then not O.Creator_Live,
             "the creator's exit keeps an adopted object");
      Close (O, 1, Writable => True, Adopted => False, Result => R);
      Check (R.Counted and then not R.Began_Ending and then O.State = Live,
             "the creator's own capability closing changes nothing for the adopter");
      Close (O, 1, Writable => False, Adopted => True, Result => R);
      Check (R.Began_Ending and then O.State = Ending and then O.Gen = 2 and then R.Release,
             "the last adopter leaving a dead creator ends the object");

      O := Fresh;
      Creator_Exit (O, Ended_Now);
      Check (Ended_Now and then O.State = Ending and then O.Handles = 0,
             "the creator's exit with no adopter ends the object");
      declare
         Freed : Boolean;
      begin
         Release_Ended (O, Freed);
         Check (not Freed and then not O.Released, "an Ending object is not released");
         Finish_Ending (O);
         Release_Ended (O, Freed);
         Check (Freed and then O.Released and then O.State = Ended,
                "an Ended object with no mapping releases its frames");
      end;

      O := Fresh;
      Copy_Counted (O, 1, Writable => False);
      Adopt (O, 1, Already => False, Reserved => True, Result => Ad);
      Creator_Exit (O, Ended_Now);
      Unadopt (O, 1, R);
      Check (R.Began_Ending and then O.State = Ending and then O.Gen = 2 and then O.Handles = 0
             and then O.Adopters = 0, "an unadopt can end it too (MO-6)");
   end Test_Adoption;

   ---------------------------------------------------------------------------
   procedure Test_Revoke is
      O : Object := Fresh (RWXG);
      M_Own, M_Other : Mapping;
      Map : Map_Result;
      Rv : Revoke_Result;
      Ended_Now, Now : Boolean;
   begin
      Copy_Counted (O, 1, Writable => True);
      Copy_Counted (O, 1, Writable => False);
      Map_Begin (O, 1, RW, Map_Read_Write, A, M_Own, Map);
      Check (Map = Mapped, "the revoker maps");
      Map_Begin (O, 1, RO, Map_Read, B, M_Other, Map);
      Check (Map = Mapped and then O.Attached = 2, "another holder maps");
      Map_Done (M_Own);
      Map_Done (M_Other);
      Revoke (O, 1, RW, Adopter => False, Result => Rv, Began_Ending => Ended_Now);
      Check (Rv = Rights_Refused and then O.Gen = 1 and then O.Handles = 3,
             "Revoke needs RIGHT_REVOKE (only the root has it)");
      Revoke (O, 1, RWXG, Adopter => False, Result => Rv, Began_Ending => Ended_Now);
      Check (Rv = Revoked and then O.Gen = 2 and then O.Handles = 1 and then O.Writers = 1
             and then not Ended_Now, "revoke keeps only the revoker counted");
      Mark (O, M_Own, Own => True, Marked_Now => Now);
      Check (not Now, "the revoker's own mapping is not marked");
      Restamp_Own (O, M_Own);
      Mark (O, M_Other, Own => False, Marked_Now => Now);
      Check (Now and then M_Other.Phase = Retiring and then O.Retiring_Marked = 1,
             "the other holder's mapping is marked");
      Mark (O, M_Other, Own => False, Marked_Now => Now);
      Check (not Now and then O.Retiring_Marked = 1, "marked once");
      Revoke (O, 1, RWXG, Adopter => False, Result => Rv, Began_Ending => Ended_Now);
      Check (Rv = Stale and then O.Gen = 2, "a stale capability revokes nothing");

      -- The generation budget (MO-8): Revoke stops one short of the limit.
      O := Fresh;
      O.Gen := Generation_Limit - 1;
      Revoke (O, O.Gen, RWXG, Adopter => False, Result => Rv, Began_Ending => Ended_Now);
      Check (Rv = Epoch_Exhausted and then O.Gen = Generation_Limit - 1,
             "Revoke is refused at the limit minus one");
      End_Object (O);
      Check (O.State = Ending and then O.Gen = Generation_Limit,
             "End still has its advance");
   end Test_Revoke;

   ---------------------------------------------------------------------------
   procedure Test_Seal is
      O : Object := Fresh (RWXG);
      M_W, M_X, M_X2 : Mapping;
      Map : Map_Result;
      S : Seal_Result;
      P : Progress := (Pages => 8, others => <>);
      Fin : Finalize_Result;
      Release : Boolean;
      First, Count : Page_Total;
      Stopped : Boolean;
   begin
      Map_Begin (O, 1, RX, Map_Read_Execute, A, M_X, Map);
      Check (Map = Not_Sealed and then O.Attached = 0, "RX needs Sealed");
      Map_Begin (O, 1, RW, Map_Read_Write, A, M_W, Map);
      Check (Map = Mapped, "RW before the seal");
      Seal (O, 1, RW, Authority_Current => True, Result => S);
      Check (S = Rights_Refused and then not O.Sealed, "Seal needs write and execute");
      Seal (O, 1, RWXG, Authority_Current => False, Result => S);
      Check (S = Not_Authorized and then not O.Sealed, "Seal needs the code-object authority");
      Seal (O, 1, RWXG, Authority_Current => True, Result => S);
      Check (S = Writable_Mapped and then not O.Sealed, "Seal is refused with a writable mapping");
      -- Retire the RW mapping: it counts until the covering round.
      Install_Chunk (P, 8, First, Count, Stopped);
      Detach (M_W, Closed => False);
      Deliver_Unmap (P);
      Retire_Chunk (P, 8, Begun => 5, First => First, Count => Count);
      Check (Count = 8 and then Pass_Done (P), "the clear pass edits every page");
      Finalize (O, M_W, P, Completed => 5, Result => Fin, Release => Release);
      Check (Fin = Not_Yet and then O.Writable_Attached = 1,
             "no finalize before a round that began after the edit completed (MO-9)");
      Seal (O, 1, RWXG, Authority_Current => True, Result => S);
      Check (S = Writable_Mapped, "Seal still refused while the RW translation may be cached");
      Finalize (O, M_W, P, Completed => 6, Result => Fin, Release => Release);
      Check (Fin = Gone_Now and then O.Writable_Attached = 0 and then not O.Mapped_By (A),
             "finalized after the covering round");
      Finalize (O, M_W, P, Completed => 7, Result => Fin, Release => Release);
      Check (Fin = Already_Final and then O.Attached = 0, "finalize is idempotent");
      Seal (O, 1, RWXG, Authority_Current => True, Result => S);
      Check (S = Sealed_Now and then O.Sealed, "sealed");
      Map_Begin (O, 1, RW, Map_Read_Write, B, M_W, Map);
      Check (Map = Sealed_Refused, "RW refused for ever after the seal (MO-3)");
      Map_Begin (O, 1, RX, Map_Read_Execute, A, M_X, Map);
      Check (Map = Mapped and then O.Exec_Attached = 1, "RX after the seal");
      Map_Begin (O, 1, RX, Map_Read_Execute, A, M_X2, Map);
      Check (Map = Already_Mapped, "one mapping per process");
      Map_Begin (O, 1, RO, Map_Read_Execute, B, M_X2, Map);
      Check (Map = Rights_Refused, "RX needs RIGHT_EXECUTE (MO-2)");
      Seal (O, 1, RWXG, Authority_Current => True, Result => S);
      Check (S = Already_Sealed, "Seal is one-way and once");
   end Test_Seal;

   ---------------------------------------------------------------------------
   procedure Test_Progress is
      P : Progress := (Pages => 1000, others => <>);
      First, Count : Page_Total;
      Stopped : Boolean;
      O : Object := Fresh;
      M : Mapping;
      Map : Map_Result;
      Fin : Finalize_Result;
      Release : Boolean;
      Rv : Revoke_Result;
      Ended_Now, Now : Boolean;
   begin
      --  Unmap during the install (path 2 rev c, F9): Detach makes an
      --  Installing mapping Retiring, and Map_Done leaves it so (never Live
      --  with a pass set).
      Map_Begin (O, 1, RW, Map_Read_Write, A, M, Map);
      Check (Map = Mapped and then M.Phase = Installing, "an install begins");
      Detach (M, Closed => False);
      Check (M.Phase = Retiring, "unmap during install makes it Retiring");
      Map_Done (M);
      Check (M.Phase = Retiring, "Map_Done keeps it Retiring");
      Deliver_Unmap (P);
      Retire_Chunk (P, 512, 1, First, Count);
      Finalize (O, M, P, 2, Fin, Release);
      Check (Fin = Gone_Now and then not O.Mapped_By (A), "and it finalizes gone");
      P := (Pages => 1000, others => <>);

      Install_Chunk (P, 512, First, Count, Stopped);
      Check (not Stopped and then First = 0 and then Count = 512, "the first chunk");
      Deliver_Mark (P);
      Check (P.Pass = Swap, "a mark sets a swap pass");
      Install_Chunk (P, 512, First, Count, Stopped);
      Check (Stopped and then P.Installed = 512, "no install after the mark (MO-7)");
      Deliver_Unmap (P);
      Check (P.Pass = Swap and then P.Unmap_After, "an unmap during a swap waits for it");
      Retire_Chunk (P, 512, 3, First, Count);
      Check (Count = 512 and then P.Cursor = 512, "the swap pass");
      Retire_Chunk (P, 512, 3, First, Count);
      Check (Count = 0 and then P.Pass = Clear and then P.Cursor = 0,
             "the finished swap starts the owed clear pass");
      Deliver_Mark (P);
      Check (P.Pass = Clear, "a mark never downgrades a clear pass");

      -- A swap re-homes the mapping and clears its holder's bit (L3).
      P := (Pages => 4, others => <>);
      Map_Begin (O, 1, RW, Map_Read_Write, A, M, Map);
      Install_Chunk (P, 4, First, Count, Stopped);
      Map_Done (M);
      Copy_Counted (O, 1, Writable => False);
      Revoke (O, 1, RR, Adopter => False, Result => Rv, Began_Ending => Ended_Now);
      Mark (O, M, Own => False, Marked_Now => Now);
      Deliver_Mark (P);
      Retire_Chunk (P, 4, 10, First, Count);
      Finalize (O, M, P, Completed => 11, Result => Fin, Release => Release);
      Check (Fin = Rehomed and then M.Phase = Swapped and then not O.Mapped_By (A)
             and then O.Attached = 0 and then O.Retiring_Marked = 0,
             "a finished swap re-homes; the holder may map again");

      -- The re-homed record goes only after its clear pass is covered (MO-9).
      Finalize_Rehomed (M, P, Completed => 30, Result => Fin);
      Check (Fin = Not_Yet and then M.Phase = Swapped, "a swapped mapping is not gone");
      Deliver_Unmap (P);
      Retire_Chunk (P, 4, 10, First, Count);
      Check (Count = 0 and then P.Pass = Clear and then P.Cursor = 0, "its unmap owes a clear pass");
      Finalize_Rehomed (M, P, Completed => 30, Result => Fin);
      Check (Fin = Not_Yet, "not gone before the clear pass");
      Retire_Chunk (P, 4, 20, First, Count);
      Check (Count = 4 and then Pass_Done (P), "the clear pass");
      Finalize_Rehomed (M, P, Completed => 20, Result => Fin);
      Check (Fin = Not_Yet and then M.Phase = Swapped, "not gone before a covering round");
      Finalize_Rehomed (M, P, Completed => 21, Result => Fin);
      Check (Fin = Gone_Now and then M.Phase = Gone, "gone after the covering round");
      Finalize_Rehomed (M, P, Completed => 22, Result => Fin);
      Check (Fin = Already_Final, "gone once");
   end Test_Progress;

   ---------------------------------------------------------------------------
   procedure Test_Quarantine is
      O : Object := Fresh;
      M : Mapping;
      Map : Map_Result;
      R : Close_Result;
   begin
      Quarantine (O);
      Check (O.State = Quarantined and then not Releasable (O), "quarantined: never releasable");
      Map_Begin (O, 1, RW, Map_Read_Write, A, M, Map);
      Check (Map = Stale, "nothing new on a quarantined object");
      Close (O, 1, Writable => True, Adopted => False, Result => R);
      Check (not R.Release, "a close never releases a quarantined object");
   end Test_Quarantine;

   ---------------------------------------------------------------------------
   procedure Test_Capabilities is
      C : constant Capability :=
        (capType => CAP_MEMORY, rights => RW, authorityTag => 0,
         object => (ref => 77, param => 0), gen => 3);
      Ad, Mp, Un, St : Capability;
   begin
      Ad := Adopted_Capability (C, 8);
      Check (Adopted_Pages (Ad) = 8 and then Mapping_Of (Ad) = 0
             and then Capability_Derivation.Replaceable (Ad, C), "adopted");
      Mp := Mapped_Capability (Ad, 42);
      Check (Adopted_Pages (Mp) = 8 and then Mapping_Of (Mp) = 42
             and then Mp.rights = C.rights, "mapped keeps the adoption");
      Un := Mapped_Capability (Mp, No_Mapping_Slot);
      Check (Mapping_Of (Un) = 0 and then Adopted_Pages (Un) = 8, "unmapped");
      St := Restamped_Capability ((Un with delta rights => RWXG), 4);
      Check (St.gen = 4 and then St.object = Un.object and then St.rights = RWXG,
             "re-stamped: the generation only");
      Check (not Capability_Derivation.Restamps ((Un with delta gen => 4), Un),
             "a re-stamp needs RIGHT_REVOKE");
      Check (Adopted_Pages (Unadopted_Capability (St)) = 0
             and then Unadopted_Capability (St).gen = 4, "unadopted");
      Check (Ad.gen = C.gen and then Mp.gen = C.gen and then Un.gen = C.gen,
             "adopt, map and unmap keep the generation");
      Check (not Capability_Derivation.Replaceable ((Mp with delta gen => 9), Mp)
             and then not Capability_Derivation.Replaceable ((Mp with delta gen => 1), Mp),
             "Replaceable never moves a generation but by a re-stamp's one step");
   end Test_Capabilities;

   ---------------------------------------------------------------------------
   -- The in-place rewrites, in a real table (Memory_Objects.In_Place).
   procedure Test_In_Place is
      use type Tables.Handle_Check;
      use type Tables.Insert_Status;
      T : Tables.Table;
      R : Tables.Insert_Result;
      H : Tables.Handle;
      C : constant Capability :=
        (capType => CAP_MEMORY, rights => RWXG, authorityTag => 0,
         object => (ref => 77, param => 0), gen => 5);
      O, Reused : Object;
      Made : Create_Result;
      Rv : Revoke_Result;
      Ended_Now : Boolean;
   begin
      Tables.Configure (T, Owner, (Kind => Tables.Bounded, Most => 8));
      Tables.Insert (T, C, R);
      Check (R.Status = Tables.Opened, "in place: inserted");
      if R.Status /= Tables.Opened then
         return;
      end if;
      H := R.Opened_Handle;
      Rewrites.Adopt (T, H, 16);
      Check (Adopted_Pages (Rewrites.Item (T, H)) = 16 and then Rewrites.Item (T, H).gen = 5
             and then not Tables.Is_Bound (T, Tables.Slot_Of (H)), "in place: adopted");
      Rewrites.Map (T, H, 3);
      Check (Mapping_Of (Rewrites.Item (T, H)) = 3 and then Tables.Is_Bound (T, Tables.Slot_Of (H))
             and then Adopted_Pages (Rewrites.Item (T, H)) = 16, "in place: mapped and bound");
      -- Revoke re-stamps the revoker's own capability onto the new generation.
      Create (O, 5, 8, RWXG, Made);
      Rewrites.Revoke (O, T, H, Rv, Ended_Now);
      Check (Rv = Revoked and then not Ended_Now and then O.Gen = 6
             and then Rewrites.Item (T, H).gen = 6 and then Mapping_Of (Rewrites.Item (T, H)) = 3
             and then Tables.Is_Bound (T, Tables.Slot_Of (H)), "in place: revoked, re-stamped, still mapped");
      -- An ended object's root, its slot reused by an object one generation
      -- on: stale, never re-stamped onto the new object.
      Create (Reused, 7, 8, RW, Made);
      Rewrites.Revoke (Reused, T, H, Rv, Ended_Now);
      Check (Rv = Stale and then Reused.Gen = 7 and then Reused.Handles = 1
             and then Rewrites.Item (T, H).gen = 6, "in place: a stale root on a reused slot is not re-stamped");
      Rewrites.Unmap (T, H);
      Check (Mapping_Of (Rewrites.Item (T, H)) = No_Mapping_Slot
             and then not Tables.Is_Bound (T, Tables.Slot_Of (H)), "in place: unmapped and unbound");
      Rewrites.Unadopt (T, H);
      Check (Adopted_Pages (Rewrites.Item (T, H)) = 0 and then Rewrites.Item (T, H).rights = RWXG
             and then Tables.Check (T, H) = Tables.Current, "in place: unadopted, the same handle");
      Tables.Release_All (T);
   end Test_In_Place;

   procedure Test_Windows is
      package MW renames Memory_Object_Windows;
      function Count (Base : Unsigned_64; Pages : MW.Page_Count; Span : Unsigned_64)
        return Unsigned_64 is
         Last : constant Unsigned_64 := Base + Unsigned_64 (Pages) * MW.Page_Bytes - 1;
      begin
         return Last / Span - Base / Span + 1;
      end Count;
      Sizes : constant array (Positive range <>) of MW.Page_Count :=
        [1, 2, 511, 512, 513, 4095, 4096, 4097, 65_536, MW.Maximum_Pages];
      Starts : constant array (Positive range <>) of Grant_Windows.Window :=
        [0, 1, 63, 64, 65, 127, 128, Grant_Windows.Window'Last - 64, Grant_Windows.Window'Last];
      Short, Wrong : Natural := 0;
   begin
      for First of Starts loop
         for Pages of Sizes loop
            if MW.Fits (First, Pages) then
               declare
                  Base : constant Unsigned_64 := MW.Window_Address (First);
                  Exact : constant Unsigned_64 :=
                    Count (Base, Pages, MW.P1_Span) + Count (Base, Pages, MW.P2_Span)
                    + Count (Base, Pages, MW.P3_Span) + MW.Roster_Pages;
               begin
                  if MW.Need (First, Pages) < Exact then
                     Short := Short + 1;
                  elsif MW.Need (First, Pages) /= Exact then
                     Wrong := Wrong + 1;
                  end if;
               end;
            end if;
         end loop;
      end loop;
      Check (Short = 0, "windows: Need is never short");
      Check (Wrong = 0, "windows: Need is exact (P1 + P2 + P3 regions + roster)");
      Check (MW.Window_Address (0) = 16#0000_4800_0000_0000#
             and then MW.Window_Address (Grant_Windows.Window'Last) + MW.Window_Bytes = MW.Range_Limit,
             "windows: the range is [72 TiB, 72 TiB + 256 GiB)");
   end Test_Windows;

   procedure Test_Deferred_Accounting is
      O : Object;
      AR : Adopt_Result;
      Began, Release : Boolean;
      Def : Boolean;
   begin
      -- 1. Peer holds adopted object when creator exits: stays not Released -> Deferred = True.
      O := Fresh;
      Adopt (O, Gen => 1, Already => False, Reserved => True, Result => AR);
      Creator_Exit (O, Began);
      Def := False;
      Note_Exit_Accounting (O, Creator => 7, Exiting => 7, Mode => Not_Freeing, Deferred => Def);
      Check (not Began and then not O.Released and then Def,
             "MO-9: creator exit with peer adopter stays not Released -> Deferred");

      -- 2. Non-creator exiting does not set Deferred for someone else's object.
      Def := False;
      Note_Exit_Accounting (O, Creator => 7, Exiting => 9, Mode => Not_Freeing, Deferred => Def);
      Check (not Def, "MO-9: peer holder exiting does not defer on creator's object");

      -- 3. Released object handed to Async_Reaper -> Deferred = True; Sync_Freeing -> False.
      O := Fresh;
      Creator_Exit (O, Began);
      Finish_Ending (O);
      Release_Ended (O, Release);
      Check (Began and then Release and then O.Released, "MO-9: unheld creator exit releases");
      Def := False;
      Note_Exit_Accounting (O, Creator => 7, Exiting => 7, Mode => Async_Reaper, Deferred => Def);
      Check (Def, "MO-9: released object handed to Async_Reaper -> Deferred");
      Def := False;
      Note_Exit_Accounting (O, Creator => 7, Exiting => 7, Mode => Sync_Freeing, Deferred => Def);
      Check (not Def, "MO-9: released object freed synchronously -> not Deferred");
   end Test_Deferred_Accounting;

   procedure Test_ABI is
      package MA renames Memory_Object_ABI;
      use type MA.Outcome;
   begin
      Check (MA.Is_Label (MA.Map_Label) and then MA.Is_Label (MA.Unmap_Label)
             and then MA.Is_Label (MA.Revoke_Label)
             and then MA.Is_Label (MA.Adopt_Label)
             and then MA.Is_Label (MA.Unadopt_Label)
             and then MA.Is_Label (MA.Wrap_Owned_Label)
             and then not MA.Is_Label (MA.Wrap_Owned_Label + 1)
             and then not MA.Is_Label (MA.Create_Label - 1),
             "ABI: the label block is Create .. Wrap_Owned");
      Check (MA.Is_Outcome_Word (MA.Outcome_Word_Of (MA.Epoch_Exhausted))
             and then MA.Outcome_Word_Of (MA.Not_Mapped) = 11
             and then MA.Outcome_Word_Of (MA.Already_Mapped) = 12
             and then MA.Outcome_Word_Of (MA.Not_Creator) = 13
             and then MA.Outcome_Word_Of (MA.Already_Adopted) = 14
             and then MA.Outcome_Word_Of (MA.Not_Adopted) = 15
             and then MA.Outcome_Word_Of (MA.Epoch_Exhausted) = 16
             and then not MA.Is_Outcome_Word (17) and then not MA.Is_Outcome_Word (0),
             "ABI: outcomes 11 .. 16 appended, distinct, and in the outcome words");
   end Test_ABI;
begin
   Test_Life;
   Test_Adoption;
   Test_Revoke;
   Test_Seal;
   Test_Progress;
   Test_Quarantine;
   Test_Capabilities;
   Test_In_Place;
   Test_Windows;
   Test_Deferred_Accounting;
   Test_ABI;
   if Failures = 0 then
      Put_Line ("memory-objects: PASS (" & Checks'Image & " checks)");
   else
      Put_Line ("memory-objects: FAIL" & Failures'Image & " of" & Checks'Image);
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end Main;
