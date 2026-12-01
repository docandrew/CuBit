------------------------------------------------------------------------------
--  The S3a concurrency windows (S3A-DESIGN.md section 8): every interleaving
--  of each model enumerated. The correct model must be safe at every state
--  and settled-ok at every end (its invariant is proved with --prove); its
--  broken variant must reach an unsafe state somewhere.
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Text_IO; use Ada.Text_IO;
with Explorer;
with W1_Install;
with W1_Install.Broken;
with W2_Retire;
with W2_Retire.Broken;
with W3_Adopted_Move;
with W3_Adopted_Move.Broken;
with W4_Copy_Count;
with W4_Copy_Count.Broken;
with W5_Handle_Update;
with W5_Handle_Update.Broken;
with W6_Bindings;
with W6_Bindings.Broken;
with W7_Seal;
with W7_Seal.Broken;
with W8_Lifetime_Pin;
with W8_Lifetime_Pin.Broken;
with W9_Kill_Inflight;
with W9_Kill_Inflight.Broken;
with W10_Pending_Close;
with W10_Pending_Close.Broken;
with W11_Sibling_Map;
with W11_Sibling_Map.Broken;
with W12_Kill_Mapping;
with W12_Kill_Mapping.Broken;

procedure Main is
   Failures : Natural := 0;

   procedure Report (Name : String; Visits, Ends, Unsafe, Livelocks : Natural;
                     Broken : Boolean) is
      OK : constant Boolean :=
        (if Broken then Unsafe > 0 else Unsafe = 0 and then Ends > 0);
   begin
      Put_Line ((if OK then "  ok   " else "  FAIL ") & Name & ":" & Visits'Image
                & " states," & Ends'Image & " ends," & Unsafe'Image & " unsafe"
                & (if Livelocks > 0 then " (" & Livelocks'Image & " livelocks)" else "")
                & (if Broken then " (must be > 0)" else ""));
      if not OK then
         Failures := Failures + 1;
      end if;
   end Report;

   generic
      Name : String;
      Broken : Boolean;
      with package E is new Explorer (<>);
   procedure Check;

   procedure Check is
      R : constant E.Result := E.Run;
   begin
      Report (Name, R.Visits, R.Ends, R.Unsafe, R.Livelocks, Broken);
   end Check;

   --  The correct model: its invariant at every state (it implies Safe).
   function W1_Safe (S : W1_Install.State) return Boolean is
     (W1_Install.Invariant (S));
   package W1 is new Explorer
     (W1_Install.State, W1_Install.Step, W1_Install.Initial, W1_Install.Enabled,
      W1_Install.Apply, W1_Safe, W1_Install.Settled_Ok);
   package W1B is new Explorer
     (W1_Install.State, W1_Install.Step, W1_Install.Initial, W1_Install.Broken.Enabled,
      W1_Install.Broken.Apply, W1_Install.Safe, W1_Install.Settled_Ok);
   procedure Check_W1 is new Check ("W1 install vs revoke vs close", False, W1);
   procedure Check_W1B is new Check ("W1 broken: check and install in two holds", True, W1B);
   package W2 renames W2_Retire;
   function W2_Safe (S : W2.State) return Boolean is (W2.Invariant (S));
   function W2_On (S : W2.State; T : W2.Step) return Boolean renames W2.Enabled;
   procedure W2_No_Epoch is new W2.Broken.Apply (W2.Broken.No_Epoch);
   procedure W2_No_Rehome is new W2.Broken.Apply (W2.Broken.No_Rehome);
   procedure W2_Own_Flush is new W2.Broken.Apply (W2.Broken.Own_Flush);
   package W2C is new Explorer
     (W2.State, W2.Step, W2.Initial, W2.Enabled, W2.Apply, W2_Safe, W2.Settled_Ok);
   package W2Ba is new Explorer
     (W2.State, W2.Step, W2.Initial, W2_On, W2_No_Epoch, W2.Safe, W2.Settled_Ok);
   package W2Bb is new Explorer
     (W2.State, W2.Step, W2.Initial, W2_On, W2_No_Rehome, W2.Safe, W2.Settled_Ok);
   package W2Bc is new Explorer
     (W2.State, W2.Step, W2.Initial, W2_On, W2_Own_Flush, W2.Safe, W2.Settled_Ok);
   procedure Check_W2 is new Check ("W2 retire by epoch vs release, unmap, frozen holder", False, W2C);
   procedure Check_W2a is new Check ("W2 broken (a): finalize without a later round", True, W2Ba);
   procedure Check_W2b is new Check ("W2 broken (b): swapped mapping not re-homed", True, W2Bb);
   procedure Check_W2c is new Check ("W2 broken (c): finalize waits for the holder's flush", True, W2Bc);
   package W3 renames W3_Adopted_Move;
   function W3_Safe (S : W3.State) return Boolean is (W3.Invariant (S));
   procedure W3_Late is new W3.Broken.Apply (W3.Broken.Late_Refund);
   procedure W3_Split is new W3.Broken.Apply (W3.Broken.Split_Count);
   package W3C is new Explorer
     (W3.State, W3.Step, W3.Initial, W3.Enabled, W3.Apply, W3_Safe, W3.Settled_Ok);
   package W3Ba is new Explorer
     (W3.State, W3.Step, W3.Initial, W3.Broken.Enabled, W3_Late, W3.Safe, W3.Settled_Ok);
   package W3Bb is new Explorer
     (W3.State, W3.Step, W3.Initial, W3.Broken.Enabled, W3_Split, W3.Safe, W3.Settled_Ok);
   procedure Check_W3 is new Check ("W3 adopted move vs creator/sender exit, receiver close", False, W3C);
   procedure Check_W3a is new Check ("W3 broken (a): sender refund in phase 2", True, W3Ba);
   procedure Check_W3b is new Check ("W3 broken (b): adopter count handed over in two steps", True, W3Bb);

   package W4 renames W4_Copy_Count;
   function W4_Safe (S : W4.State) return Boolean is (W4.Invariant (S));
   function W4_On_Blind is new W4.Broken.Enabled (W4.Broken.Blind_Count);
   procedure W4_Blind is new W4.Broken.Apply (W4.Broken.Blind_Count);
   function W4_On_Sat is new W4.Broken.Enabled (W4.Broken.Saturating);
   procedure W4_Sat is new W4.Broken.Apply (W4.Broken.Saturating);
   package W4C is new Explorer
     (W4.State, W4.Step, W4.Initial, W4.Enabled, W4.Apply, W4_Safe, W4.Settled_Ok);
   package W4Ba is new Explorer
     (W4.State, W4.Step, W4.Initial, W4_On_Blind, W4_Blind, W4.Safe, W4.Settled_Ok);
   package W4Bb is new Explorer
     (W4.State, W4.Step, W4.Broken.Saturating_Initial, W4_On_Sat, W4_Sat, W4.Safe,
      W4.Settled_Ok);
   procedure Check_W4 is new Check ("W4 meeting copy count vs revoke, end at the limit", False, W4C);
   procedure Check_W4a is new Check ("W4 broken (a): count without the generation", True, W4Ba);
   procedure Check_W4b is new Check ("W4 broken (b): revoke to the limit, End saturates", True, W4Bb);
   package W5 renames W5_Handle_Update;
   function W5_Safe (S : W5.State) return Boolean is (W5.Invariant (S));
   function W5_On_Adopt is new W5.Broken.Enabled (W5.Broken.Split_Adopt);
   procedure W5_Adopt is new W5.Broken.Apply (W5.Broken.Split_Adopt);
   function W5_On_Map is new W5.Broken.Enabled (W5.Broken.Split_Map);
   procedure W5_Map is new W5.Broken.Apply (W5.Broken.Split_Map);
   package W5C is new Explorer
     (W5.State, W5.Step, W5.Initial, W5.Enabled, W5.Apply, W5_Safe, W5.Settled_Ok);
   package W5Ba is new Explorer
     (W5.State, W5.Step, W5.Initial, W5_On_Adopt, W5_Adopt, W5.Safe, W5.Settled_Ok);
   package W5Bb is new Explorer
     (W5.State, W5.Step, W5.Initial, W5_On_Map, W5_Map, W5.Safe, W5.Settled_Ok);
   procedure Check_W5 is new Check ("W5 adopt and map vs sibling close and move", False, W5C);
   procedure Check_W5a is new Check ("W5 broken (a): adopt in two holds", True, W5Ba);
   procedure Check_W5b is new Check ("W5 broken (b): map binds the slot in a later hold", True, W5Bb);

   package W6 renames W6_Bindings;
   function W6_Safe (S : W6.State) return Boolean is (W6.Invariant (S));
   package W6K is new Explorer
     (W6.State, W6.Step, W6.Kept_Initial, W6.Enabled, W6.Apply, W6_Safe, W6.Settled_Ok);
   package W6C is new Explorer
     (W6.State, W6.Step, W6.Cut_Initial, W6.Enabled, W6.Apply, W6_Safe, W6.Settled_Ok);
   package W6B is new Explorer
     (W6.State, W6.Step, W6.Cut_Initial, W6.Enabled, W6.Broken.Apply, W6.Safe, W6.Settled_Ok);
   procedure Check_W6K is new Check ("W6 bindings vs revoke (binder is the revoker)", False, W6K);
   procedure Check_W6C is new Check ("W6 bindings vs revoke (binder is another handle)", False, W6C);
   procedure Check_W6B is new Check ("W6 broken: event ignores the binder's generation", True, W6B);

   package W7 renames W7_Seal;
   function W7_Safe (S : W7.State) return Boolean is (W7.Invariant (S));
   procedure W7_Early is new W7.Broken.Apply (W7.Broken.Early_Count);
   procedure W7_RW is new W7.Broken.Apply (W7.Broken.RW_After_Seal);
   procedure W7_RX is new W7.Broken.Apply (W7.Broken.RX_Unsealed);
   package W7W is new Explorer
     (W7.State, W7.Step, W7.RW_Initial, W7.Enabled, W7.Apply, W7_Safe, W7.Settled_Ok);
   package W7X is new Explorer
     (W7.State, W7.Step, W7.RX_Initial, W7.Enabled, W7.Apply, W7_Safe, W7.Settled_Ok);
   package W7Ba is new Explorer
     (W7.State, W7.Step, W7.RW_Initial, W7.Enabled, W7_Early, W7.Safe, W7.Settled_Ok);
   package W7Bb is new Explorer
     (W7.State, W7.Step, W7.RW_Initial, W7.Enabled, W7_RW, W7.Safe, W7.Settled_Ok);
   package W7Bc is new Explorer
     (W7.State, W7.Step, W7.RX_Initial, W7.Enabled, W7_RX, W7.Safe, W7.Settled_Ok);
   procedure Check_W7W is new Check ("W7 seal vs another process mapping RW", False, W7W);
   procedure Check_W7X is new Check ("W7 seal vs another process mapping RX", False, W7X);
   procedure Check_W7a is new Check ("W7 broken (a): writable count falls before the flush", True, W7Ba);
   procedure Check_W7b is new Check ("W7 broken (b): map RW ignores Sealed", True, W7Bb);
   procedure Check_W7c is new Check ("W7 broken (c): map RX without Sealed", True, W7Bc);

   package W8 renames W8_Lifetime_Pin;
   function W8_Safe (S : W8.State) return Boolean is (W8.Invariant (S));
   package W8C is new Explorer
     (W8.State, W8.Step, W8.Initial, W8.Enabled, W8.Apply, W8_Safe, W8.Settled_Ok);
   function W8_On_No_Pin is new W8.Broken.Enabled (W8.Broken.No_Pin);
   procedure W8_No_Pin is new W8.Broken.Apply (W8.Broken.No_Pin);
   function W8_On_No_Wake is new W8.Broken.Enabled (W8.Broken.No_Wake);
   procedure W8_No_Wake is new W8.Broken.Apply (W8.Broken.No_Wake);
   function W8_On_Freeze is new W8.Broken.Enabled (W8.Broken.Freeze_Pinned);
   procedure W8_Freeze is new W8.Broken.Apply (W8.Broken.Freeze_Pinned);
   package W8Ba is new Explorer
     (W8.State, W8.Step, W8.Initial, W8_On_No_Pin, W8_No_Pin, W8.Safe, W8.Settled_Ok);
   package W8Bb is new Explorer
     (W8.State, W8.Step, W8.Initial, W8_On_No_Wake, W8_No_Wake, W8.Safe, W8.Settled_Ok);
   package W8Bc is new Explorer
     (W8.State, W8.Step, W8.Initial, W8_On_Freeze, W8_Freeze, W8.Safe, W8.Settled_Ok);
   procedure Check_W8 is new Check ("W8 foreign chunk vs holder exit, reaper wake, pid reuse", False, W8C);
   procedure Check_W8a is new Check ("W8 broken (a): no lifetime pin", True, W8Ba);
   procedure Check_W8b is new Check ("W8 broken (b): no wake at the last unpin", True, W8Bb);
   procedure Check_W8c is new Check ("W8 broken (c): pinner descheduled while pinned", True, W8Bc);
   package W9 renames W9_Kill_Inflight;
   function W9_Safe (S : W9.State) return Boolean is (W9.Invariant (S));
   package W9C is new Explorer
     (W9.State, W9.Step, W9.Initial, W9.Enabled, W9.Apply, W9_Safe, W9.Settled_Ok);
   function W9_On_Half is new W9.Broken.Enabled (W9.Broken.Free_Then_Advance);
   procedure W9_Half is new W9.Broken.Apply (W9.Broken.Free_Then_Advance);
   function W9_On_First is new W9.Broken.Enabled (W9.Broken.Created_First);
   procedure W9_First is new W9.Broken.Apply (W9.Broken.Created_First);
   package W9Ba is new Explorer
     (W9.State, W9.Step, W9.Initial, W9_On_Half, W9_Half, W9.Safe, W9.Settled_Ok);
   package W9Bb is new Explorer
     (W9.State, W9.Step, W9.Initial, W9_On_First, W9_First, W9.Safe, W9.Settled_Ok);
   procedure Check_W9 is new Check ("W9 kill vs Building and Freeing, exit release order", False, W9C);
   procedure Check_W9a is new Check ("W9 broken (a): a window between free and cursor advance", True, W9Ba);
   procedure Check_W9b is new Check ("W9 broken (b): exit step (3) before step (1)", True, W9Bb);
   package W10 renames W10_Pending_Close;
   function W10_Safe (S : W10.State) return Boolean is (W10.Invariant (S));
   package W10C is new Explorer
     (W10.State, W10.Step, W10.Initial, W10.Enabled, W10.Apply, W10_Safe, W10.Settled_Ok);
   function W10_On_None is new W10.Broken.Enabled (W10.Broken.No_Record);
   procedure W10_None is new W10.Broken.Apply (W10.Broken.No_Record);
   function W10_On_Late is new W10.Broken.Enabled (W10.Broken.Late_Clear);
   procedure W10_Late is new W10.Broken.Apply (W10.Broken.Late_Clear);
   --  Broken: unsafe (ended twice) or an unsettled end (never ended).
   function W10_Ok_Settled (S : W10.State) return Boolean is (W10.Settled_Ok (S));
   package W10Ba is new Explorer
     (W10.State, W10.Step, W10.Initial, W10_On_None, W10_None, W10.Safe, W10_Ok_Settled);
   package W10Bb is new Explorer
     (W10.State, W10.Step, W10.Initial, W10_On_Late, W10_Late, W10.Safe, W10_Ok_Settled);
   procedure Check_W10 is new Check ("W10 a recorded close vs kill and teardown", False, W10C);
   procedure Check_W10a is new Check ("W10 broken (a): no record (orphaned)", True, W10Ba);
   procedure Check_W10b is new Check ("W10 broken (b): the record cleared later (ended twice)", True, W10Bb);
   package W11 renames W11_Sibling_Map;
   function W11_Safe (S : W11.State) return Boolean is (W11.Invariant (S));
   package W11C is new Explorer
     (W11.State, W11.Step, W11.Initial, W11.Enabled, W11.Apply, W11_Safe, W11.Settled_Ok);
   procedure Check_W11 is new Check ("W11 sibling Map, Unmap and a reused record", False, W11C);
   generic
      V : W11.Broken.Variant;
      Name : String;
   procedure Check_W11_Broken;
   procedure Check_W11_Broken is
      function On is new W11.Broken.Enabled (V);
      procedure Go is new W11.Broken.Apply (V);
      function Ok (S : W11.State) return Boolean is (W11.Settled_Ok (S));
      package E is new Explorer (W11.State, W11.Step, W11.Initial, On, Go, W11.Safe, Ok);
      procedure Run is new Check (Name, True, E);
   begin
      Run;
   end Check_W11_Broken;
   procedure Check_W11a is new Check_W11_Broken
     (W11.Broken.Late_Clear, "W11 broken (a): the slot cleared after the Detach hold");
   procedure Check_W11b is new Check_W11_Broken
     (W11.Broken.Uncovered, "W11 broken (b): freed before a covering round");
   procedure Check_W11c is new Check_W11_Broken
     (W11.Broken.No_Life_Check, "W11 broken (c): Map_Done without the life check");
   procedure Check_W11d is new Check_W11_Broken
     (W11.Broken.Double_Cancel, "W11 broken (d): Unbound cancelled without a claim");
   procedure Check_W11e is new Check_W11_Broken
     (W11.Broken.Rollback_Reuse, "W11 broken (e): the rollback after slot reuse");
   procedure Check_W11f is new Check_W11_Broken
     (W11.Broken.Record_First, "W11 broken (f): the chunk recorded before its tables");
   procedure Check_W11g is new Check_W11_Broken
     (W11.Broken.Keep_Installing, "W11 broken (g): Detach leaves Installing");
   package W12 renames W12_Kill_Mapping;
   function W12_Safe (S : W12.State) return Boolean is (W12.Invariant (S));
   package W12C is new Explorer
     (W12.State, W12.Step, W12.Initial, W12.Enabled, W12.Apply, W12_Safe, W12.Settled_Ok);
   procedure Check_W12 is new Check ("W12 kill at every window of a map's life, then the exit", False, W12C);
   generic
      V : W12.Broken.Variant;
      Name : String;
   procedure Check_W12_Broken;
   procedure Check_W12_Broken is
      function On is new W12.Broken.Enabled (V);
      procedure Go is new W12.Broken.Apply (V);
      function Ok (S : W12.State) return Boolean is (W12.Settled_Ok (S));
      package E is new Explorer (W12.State, W12.Step, W12.Initial, On, Go, W12.Safe, Ok);
      procedure Run is new Check (Name, True, E);
   begin
      Run;
   end Check_W12_Broken;
   procedure Check_W12a is new Check_W12_Broken
     (W12.Broken.Table_Walk, "W12 broken (a): the takeover walks the handles (a killed Unmap missed)");
   procedure Check_W12b is new Check_W12_Broken
     (W12.Broken.Tables_First, "W12 broken (b): step 2m after page-table teardown");
   procedure Check_W12c is new Check_W12_Broken
     (W12.Broken.No_Claim, "W12 broken (c): the takeover leaves Unbound");
   procedure Check_W12d is new Check_W12_Broken
     (W12.Broken.Split_Reserve, "W12 broken (d): Reserve and its record in two stretches");
   procedure Check_W12e is new Check_W12_Broken
     (W12.Broken.Early_Finalize, "W12 broken (e): step 2m finalizes before its round");
   procedure Check_W12f is new Check_W12_Broken
     (W12.Broken.Account_First, "W12 broken (f): the account closes before step 2m");
begin
   Check_W1;
   Check_W1B;
   Check_W2;
   Check_W2a;
   Check_W2b;
   Check_W2c;
   Check_W3;
   Check_W3a;
   Check_W3b;
   Check_W4;
   Check_W4a;
   Check_W4b;
   Check_W5;
   Check_W5a;
   Check_W5b;
   Check_W6K;
   Check_W6C;
   Check_W6B;
   Check_W7W;
   Check_W7X;
   Check_W7a;
   Check_W7b;
   Check_W7c;
   Check_W8;
   Check_W8a;
   Check_W8b;
   Check_W8c;
   Check_W9;
   Check_W9a;
   Check_W9b;
   Check_W10;
   Check_W10a;
   Check_W10b;
   Check_W11;
   Check_W11a;
   Check_W11b;
   Check_W11c;
   Check_W11d;
   Check_W11e;
   Check_W11f;
   Check_W11g;
   Check_W12;
   Check_W12a;
   Check_W12b;
   Check_W12c;
   Check_W12d;
   Check_W12e;
   Check_W12f;
   if Failures = 0 then
      Put_Line ("memory-object-windows: PASS");
   else
      Put_Line ("memory-object-windows: FAIL" & Failures'Image);
   end if;
end Main;
