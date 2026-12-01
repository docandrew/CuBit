-- Hosted tests for Capability_Transfer (IPC-013 H1): entry decoding, move
-- and copy decisions, staging a handle list out of a sender's table (all or
-- nothing, Named_Twice), installing a bundle (all or nothing, with
-- rollback at a limit and when memory runs out), and the direct transfer a
-- reply makes.
pragma Ada_2022;
with Ada.Text_IO; use Ada.Text_IO;
with Interfaces; use Interfaces;
with Capabilities; use Capabilities;
with Capability_ABI;
with Capability_Derivation;
with Capability_Transfer; use Capability_Transfer;
with Fake_Pages;
with Test_Transfer; use Test_Transfer;
with Message_Path;

procedure Main is
   package ABI renames Capability_ABI;
   package T renames Small_Tables;
   package M renames Small;
   use type ABI.Refusal;
   use type T.Handle_Check;
   use type T.Insert_Status;
   use type T.Slot_Base;
   use type M.Install_Status;
   use type M.Direct_Status;

   Checks   : Natural := 0;
   Failures : Natural := 0;

   procedure Check (Condition : Boolean; What : String) is
   begin
      Checks := Checks + 1;
      if not Condition then
         Failures := Failures + 1;
         Put_Line ("FAIL: " & What);
      end if;
   end Check;

   GRANT_RW : constant CapabilityRights :=
     (RIGHT_READ | RIGHT_WRITE | RIGHT_GRANT => True, others => False);

   function Cap (Kind : CapabilityType; Rights : CapabilityRights;
                 Ref : Unsigned_64; Param : Unsigned_64 := 0;
                 Tag : Unsigned_64 := 0) return Capability is
     ((capType => Kind, rights => Rights, authorityTag => Tag,
       object => (ref => Ref, param => Param), gen => 3));

   function Move_Words (Source : Unsigned_64) return ABI.Derivation is
     ([ABI.Source => Source, others => 0]);

   function Copy_Words (Source : Unsigned_64; Rights : Unsigned_64;
                        Badge : Unsigned_64 := 0) return ABI.Derivation is
     ([ABI.Source => Source, ABI.Rights => Rights,
       ABI.Flags  => ABI.Copy_Handle or (if Badge /= 0 then ABI.Set_Tag else 0),
       ABI.Tag    => Badge, others => 0]);

   function Move (Source : Unsigned_64) return Entry_Request is
     (Decode_Entry (Move_Words (Source)));

   function Copy (Source : Unsigned_64; Rights : Unsigned_64;
                  Badge : Unsigned_64 := 0) return Entry_Request is
     (Decode_Entry (Copy_Words (Source, Rights, Badge)));

   No_Entries : constant Entry_Array :=
     [others => (Source => 0, Mode => Capability_Transfer.Move, As => <>)];

   function Insert (Table : in out T.Table; C : Capability) return Unsigned_64 is
      R : T.Insert_Result;
   begin
      T.Insert (Table, C, R);
      if R.Status /= T.Opened then
         raise Program_Error with "fixture insert refused";
      end if;
      return T.To_Word (R.Opened_Handle);
   end Insert;

   function Item (Table : T.Table; Word : Unsigned_64) return Capability is
      L : constant T.Lookup_Result := T.Lookup (Table, T.From_Word (Word));
   begin
      return (if L.Check = T.Current then L.Item else NULL_CAPABILITY);
   end Item;

   function State (Table : T.Table; Word : Unsigned_64) return T.Handle_Check is
     (T.Check (Table, T.From_Word (Word)));

   ---------------------------------------------------------------------------
   procedure Test_Decoding is
   begin
      Check (Entry_Well_Formed (Move_Words (5)), "a bare move is well formed");
      Check (not Entry_Well_Formed ([ABI.Source => 5, ABI.Rights => ABI.Right_Read,
                                     others => 0]),
             "a move with rights is malformed (a move never changes them)");
      Check (not Entry_Well_Formed ([ABI.Source => 5, ABI.Flags => ABI.Set_Tag,
                                     ABI.Tag => 7, others => 0]),
             "a move with a badge is malformed");
      Check (not Entry_Well_Formed ([ABI.Source => 5, ABI.Flags => 2 ** 9,
                                     others => 0]),
             "unknown flag bits are malformed");
      Check (Entry_Well_Formed (Copy_Words (5, ABI.Right_Read)), "a copy is well formed");
      Check (not Entry_Well_Formed
               ([ABI.Source => 5, ABI.Flags => ABI.Copy_Handle or ABI.Set_Tag,
                 others => 0]),
             "a copy setting a zero badge is malformed");
      Check (Move (5).Mode = Capability_Transfer.Move
             and then Copy (5, ABI.Right_Read).Mode = Capability_Transfer.Copy,
             "the copy flag selects the mode");
   end Test_Decoding;

   ---------------------------------------------------------------------------
   procedure Test_Decisions is
      No_Grant : constant Capability := Cap (CAP_ENDPOINT, READ_WRITE, 9);
      Granting : constant Capability := Cap (CAP_ENDPOINT, GRANT_RW, 9);
      Reply    : constant Capability := Cap (CAP_REPLY, GRANT_RW, 9);
      Vec_Root : constant Capability :=
        (capType => CAP_IRQ, rights => GRANT_RW, authorityTag => NO_AUTHORITY_TAG,
         object => (ref => 16#10_0000#, param => 0), gen => 1);
      Vec_RO   : constant Capability :=
        (capType => CAP_IRQ, rights => READ_ONLY, authorityTag => NO_AUTHORITY_TAG,
         object => (ref => 16#10_0000#, param => 4), gen => 1);
      O        : Outcome;
   begin
      O := Decide (No_Grant, Move (1));
      Check (O.Accepted and then O.Sent = No_Grant,
             "a move needs no Grant and sends the capability unchanged");
      O := Decide (No_Grant, Copy (1, ABI.Right_Read));
      Check (not O.Accepted and then O.Why = ABI.Insufficient_Rights,
             "a copy without Grant is refused");
      O := Decide (Granting, Copy (1, ABI.Right_Read));
      Check (O.Accepted and then O.Sent.rights = READ_ONLY
             and then O.Sent.object = Granting.object,
             "a copy with Grant narrows rights");
      O := Decide (Cap (CAP_ENDPOINT, (RIGHT_READ | RIGHT_GRANT => True, others => False), 9),
                   Copy (1, ABI.Right_Read or ABI.Right_Write));
      Check (not O.Accepted and then O.Why = ABI.Would_Amplify,
             "a copy never widens rights");
      O := Decide (Granting, Copy (1, ABI.Right_Read, Badge => 16#B0B#));
      Check (O.Accepted and then O.Sent.authorityTag = 16#B0B#,
             "a copy badges an untagged endpoint");
      Check (O.Sent.gen = Granting.gen,
             "a badged copy (Mint_Send) keeps its source's generation: a Revoke stales it too");
      O := Decide (Cap (CAP_ENDPOINT, GRANT_RW, 9, Tag => 4),
                   Copy (1, ABI.Right_Read, Badge => 16#B0B#));
      Check (not O.Accepted and then O.Why = ABI.Would_Amplify,
             "a copy never rebadges a tagged endpoint");
      --  Revoke stays with the owner (S2b): an endpoint leaves its table
      --  without RIGHT_REVOKE, moved or copied; other rights are kept.
      declare
         Owner : constant Capability :=
           Cap (CAP_ENDPOINT, (RIGHT_READ | RIGHT_WRITE | RIGHT_GRANT | RIGHT_REVOKE => True,
                               others => False), 9);
      begin
         O := Decide (Owner, Move (1));
         Check (O.Accepted and then not O.Sent.rights (RIGHT_REVOKE)
                and then O.Sent.rights (RIGHT_GRANT) and then O.Sent.object = Owner.object,
                "a moved endpoint loses Revoke and keeps the rest");
         O := Decide (Owner, Copy (1, ABI.Right_Read or ABI.Right_Revoke));
         Check (O.Accepted and then not O.Sent.rights (RIGHT_REVOKE) and then O.Sent.rights (RIGHT_READ),
                "a copied endpoint never carries Revoke");
      end;
      --  Memory objects (S3a, CD-X): a copy names the same object with its
      --  kernel-written parameter cleared; neither a copy nor a move
      --  carries Revoke; a copy that keeps execute has no write; a
      --  write-and-execute root never moves, but may give copies that are
      --  not both.
      declare
         RWX_Root : constant Capability :=
           Cap (CAP_MEMORY, (RIGHT_READ | RIGHT_WRITE | RIGHT_EXECUTE | RIGHT_GRANT
                             | RIGHT_REVOKE => True, others => False), 21,
                Param => 16#0000_0007_0000_0040#);
         RW_Root : constant Capability :=
           Cap (CAP_MEMORY, (RIGHT_READ | RIGHT_WRITE | RIGHT_GRANT | RIGHT_REVOKE => True,
                             others => False), 22, Param => 16#40#);
         RX_End : constant Capability :=
           Cap (CAP_MEMORY, (RIGHT_READ | RIGHT_EXECUTE => True, others => False), 21);
      begin
         O := Decide (RWX_Root, Move (1));
         Check (not O.Accepted and then O.Why = ABI.Not_Transferable,
                "a write-and-execute memory capability never moves");
         O := Decide (RWX_Root, Copy (1, ABI.Right_Read or ABI.Right_Write or ABI.Right_Execute));
         Check (not O.Accepted and then O.Why = ABI.Write_With_Execute,
                "a copy never has write and execute together (its own refusal word)");
         O := Decide (RWX_Root, Copy (1, ABI.Right_Read or ABI.Right_Execute or ABI.Right_Revoke));
         Check (O.Accepted and then O.Sent.rights (RIGHT_EXECUTE)
                and then not O.Sent.rights (RIGHT_WRITE) and then not O.Sent.rights (RIGHT_REVOKE)
                and then O.Sent.object.ref = 21 and then O.Sent.object.param = 0,
                "an execute-only copy of the root: no Revoke, never adopted or mapped");
         O := Decide (RWX_Root, Copy (1, ABI.Right_Read or ABI.Right_Write));
         Check (O.Accepted and then O.Sent.rights (RIGHT_WRITE)
                and then not O.Sent.rights (RIGHT_EXECUTE) and then O.Sent.object.param = 0,
                "a write-only copy of the root (Seal decides what may be mapped)");
         O := Decide (RW_Root, Move (1));
         Check (O.Accepted and then O.Sent.object = RW_Root.object
                and then not O.Sent.rights (RIGHT_REVOKE) and then O.Sent.rights (RIGHT_WRITE),
                "a moved memory capability keeps its object (its adoption) and loses Revoke");
         O := Decide (RW_Root, Copy (1, ABI.Right_Read or ABI.Right_Execute));
         Check (not O.Accepted and then O.Why = ABI.Would_Amplify,
                "a copy never adds execute");
         O := Decide (RX_End, Move (1));
         Check (O.Accepted and then O.Sent.rights (RIGHT_EXECUTE) and then not O.Sent.rights (RIGHT_WRITE),
                "an execute-only end moves");
         O := Decide (RX_End, Copy (1, ABI.Right_Read));
         Check (not O.Accepted and then O.Why = ABI.Insufficient_Rights,
                "an end without Grant is never copied");
         Check (Capability_Derivation.Replaceable
                  ((RW_Root with delta object => (ref => 22, param => 16#99#)), RW_Root),
                "Replaceable: a new parameter, the same generation");
         Check (not Capability_Derivation.Replaceable
                  ((RW_Root with delta object => (ref => 22, param => 16#99#), gen => 4), RW_Root),
                "Replaceable: never a new parameter and a new generation together");
         Check (Capability_Derivation.Replaceable ((RW_Root with delta gen => 4), RW_Root),
                "Replaceable: a re-stamp, one generation on");
         Check (not Capability_Derivation.Replaceable ((RW_Root with delta gen => 5), RW_Root)
                and then not Capability_Derivation.Replaceable ((RW_Root with delta gen => 2), RW_Root),
                "Replaceable: a re-stamp moves exactly one generation forward");
         Check (not Capability_Derivation.Replaceable
                  ((RW_Root with delta rights => (RW_Root.rights with delta RIGHT_EXECUTE => True)),
                   RW_Root),
                "Replaceable: never a right the old entry lacked");
         Check (not Capability_Derivation.Replaceable
                  ((RW_Root with delta object => (ref => 23, param => 0)), RW_Root),
                "Replaceable: never another object");
      end;
      O := Decide (Reply, Move (1));
      Check (not O.Accepted and then O.Why = ABI.Not_Transferable, "a reply never moves");
      O := Decide (Reply, Copy (1, ABI.Right_Read));
      Check (not O.Accepted and then O.Why = ABI.Not_Transferable, "a reply is never copied");
      O := Decide (Vec_Root, Move (1));
      Check (not O.Accepted and then O.Why = ABI.Not_Transferable,
             "a root device-vector authority never moves");
      O := Decide (Vec_RO, Move (1));
      Check (O.Accepted and then O.Sent = Vec_RO,
             "an allocated read-only device-vector capability may move once");
      O := Decide (Vec_Root, Copy (1, ABI.Right_Read));
      Check (not O.Accepted and then O.Why = ABI.Not_Transferable,
             "a root device-vector capability is never copied");
      O := Decide (Vec_RO, Copy (1, ABI.Right_Read));
      Check (not O.Accepted, "an allocated device-vector capability is never copied");
   end Test_Decisions;

   ---------------------------------------------------------------------------
   procedure Test_Meet is
      A, B    : T.Table;
      E1, E2, E3 : Unsigned_64;
      Entries : Entry_Array := No_Entries;
      Items   : Bundle;
      Handles : M.Handle_Array;
      R       : M.Direct_Result;
      Live, Live_B : T.Slot_Count;
   begin
      E1 := Insert (A, Cap (CAP_ENDPOINT, READ_WRITE, 11));
      E2 := Insert (A, Cap (CAP_ENDPOINT, GRANT_RW, 12));
      E3 := Insert (A, Cap (CAP_PROCESS, GRANT_RW, 13));
      Live := T.Live_Count (A);
      Live_B := T.Live_Count (B);

      -- Refused: entry 2 is stale. Nothing moves.
      Entries (1) := Move (E1);
      Entries (2) := Move (E3 + 2 ** 33);   -- a generation never issued
      M.Transfer_Direct (A, B, Entries, 2, Handles, Items, R);
      Check (R.Status = M.Entry_Refused and then R.At_Entry = 2 and then R.Why = ABI.Invalid_Handle,
             "meet: the refused entry is named");
      Check (State (A, E1) = T.Current and then T.Live_Count (A) = Live
             and then T.Live_Count (B) = Live_B,
             "meet: a refusal moves nothing (all or nothing)");

      -- Refused: one handle moved and copied.
      Entries (1) := Copy (E2, ABI.Right_Read);
      Entries (2) := Move (E2);
      M.Transfer_Direct (A, B, Entries, 2, Handles, Items, R);
      Check (R.Status = M.Entry_Refused and then R.At_Entry = 2 and then R.Why = ABI.Named_Twice,
             "meet: a moved handle named again is refused");
      Entries (1) := Move (E1);
      Entries (2) := Move (E1);
      M.Transfer_Direct (A, B, Entries, 2, Handles, Items, R);
      Check (R.Status = M.Entry_Refused and then R.At_Entry = 1 and then R.Why = ABI.Named_Twice,
             "meet: a handle moved twice is refused");
      Check (State (A, E1) = T.Current and then State (A, E2) = T.Current
             and then T.Live_Count (A) = Live,
             "meet: Named_Twice moves nothing");

      -- Refused: copy without Grant, after an admissible move.
      Entries (1) := Move (E3);
      Entries (2) := Copy (E1, ABI.Right_Read);
      M.Transfer_Direct (A, B, Entries, 2, Handles, Items, R);
      Check (R.Status = M.Entry_Refused and then R.At_Entry = 2
             and then R.Why = ABI.Insufficient_Rights and then State (A, E3) = T.Current,
             "meet: a copy without Grant refuses the whole message");

      -- Accepted: move E1, copy E2 narrowed, copy E2 again badged.
      Entries (1) := Move (E1);
      Entries (2) := Copy (E2, ABI.Right_Read);
      Entries (3) := Copy (E2, ABI.Right_Write, Badge => 77);
      M.Transfer_Direct (A, B, Entries, 3, Handles, Items, R);
      Check (R.Status = M.Transferred and then Items.Count = 3, "meet: accepted");
      Check (State (A, E1) = T.Stale,
             "meet: a moved handle left the sender in the meeting");
      Check (State (A, E2) = T.Current and then State (A, E3) = T.Current,
             "meet: copied and unnamed handles stay");
      Check (T.Live_Count (A) = Live - 1 and then T.Live_Count (B) = Live_B + 3,
             "meet: the counts move by the moves and the arrivals");
      Check (Item (B, T.To_Word (Handles (1))) = Cap (CAP_ENDPOINT, READ_WRITE, 11),
             "meet: the moved capability arrives unchanged");
      Check (Item (B, T.To_Word (Handles (2))).rights = READ_ONLY
             and then Item (B, T.To_Word (Handles (3))).authorityTag = 77,
             "meet: copies are narrowed and badged");
      -- The old word names nothing now: sending it again is refused.
      Entries (1) := Move (E1);
      M.Transfer_Direct (A, B, Entries, 1, Handles, Items, R);
      Check (R.Status = M.Entry_Refused and then R.Why = ABI.Stale_Handle,
             "meet: a moved handle's old word is stale");
      T.Release_All (A);
      T.Release_All (B);
   end Test_Meet;

   ---------------------------------------------------------------------------
   procedure Test_Install is
      B       : T.Table;
      Items   : Bundle := Empty_Bundle;
      Handles : M.Handle_Array;
      R       : M.Install_Result;
      Keep    : Unsigned_64;
      Live    : T.Slot_Count;
   begin
      for K in 1 .. 3 loop
         Items.Items (K) := Cap (CAP_ENDPOINT, READ_WRITE, Unsigned_64 (20 + K));
      end loop;
      Items.Count := 3;

      -- A limit of 3 with one entry already: the third insert reaches it.
      T.Configure (B, 1, (Kind => T.Bounded, Most => 3));
      Keep := Insert (B, Cap (CAP_PROCESS, READ_WRITE, 99));
      Live := T.Live_Count (B);
      M.Install_All (B, Items, Handles, R);
      Check (R.Status = M.Refused and then R.Why = ABI.Limit_Reached,
             "install: a full table refuses at its limit");
      Check (T.Live_Count (B) = Live and then State (B, Keep) = T.Current,
             "install: a refused install leaves the table as it was");

      -- Room for all: installed, in order, distinct, current.
      Items.Count := 2;
      M.Install_All (B, Items, Handles, R);
      Check (R.Status = M.Installed and then T.Live_Count (B) = Live + 2,
             "install: two installed");
      for K in 1 .. 2 loop
         Check (T.Check (B, Handles (K)) = T.Current
                and then Item (B, T.To_Word (Handles (K))) = Items.Items (K),
                "install: entry" & K'Image & " current with its capability");
      end loop;
      Check (T.To_Word (Handles (1)) /= T.To_Word (Handles (2))
             and then T.To_Word (Handles (1)) /= Keep,
             "install: each in its own slot");
      T.Release_All (B);
   end Test_Install;

   ---------------------------------------------------------------------------
   -- Memory runs out half-way: the slots installed are taken back.
   procedure Test_Install_Out_Of_Memory is
      B       : T.Table;
      Items   : Bundle := Empty_Bundle;
      Handles : M.Handle_Array;
      R       : M.Install_Result;
      Ignore  : Unsigned_64;
      Live    : T.Slot_Count;
   begin
      Fake_Pages.Reset;
      T.Configure (B, 1, T.Kernel_Limit_Handles);
      for K in 1 .. T.Entries_Per_Leaf - 1 loop
         Ignore := Insert (B, Cap (CAP_PROCESS, READ_WRITE, Unsigned_64 (K)));
      end loop;
      Live := T.Live_Count (B);
      for K in 1 .. 3 loop
         Items.Items (K) := Cap (CAP_ENDPOINT, READ_WRITE, Unsigned_64 (40 + K));
      end loop;
      Items.Count := 3;
      Fake_Pages.Set_Budget (0);   -- no new leaf
      M.Install_All (B, Items, Handles, R);
      Check (R.Status = M.Refused and then R.Why = ABI.Out_Of_Memory,
             "install: out of memory half-way is refused");
      Check (T.Live_Count (B) = Live, "install: the half-installed entry is rolled back");
      Fake_Pages.Clear_Budget;
      M.Install_All (B, Items, Handles, R);
      Check (R.Status = M.Installed and then T.Live_Count (B) = Live + 3,
             "install: succeeds once memory is there");
      T.Release_All (B);
   end Test_Install_Out_Of_Memory;

   ---------------------------------------------------------------------------
   procedure Test_Direct is
      A, B    : T.Table;
      E1, E2  : Unsigned_64;
      Entries : Entry_Array := No_Entries;
      Handles : M.Handle_Array;
      Items   : Bundle;
      R       : M.Direct_Result;
      Live_A  : T.Slot_Count;
   begin
      E1 := Insert (A, Cap (CAP_ENDPOINT, READ_WRITE, 31));
      E2 := Insert (A, Cap (CAP_ENDPOINT, GRANT_RW, 32));
      Live_A := T.Live_Count (A);
      Entries (1) := Move (E1);
      Entries (2) := Copy (E2, ABI.Right_Read);

      -- The requester's table is full: the replier keeps everything.
      T.Configure (B, 2, (Kind => T.Bounded, Most => 1));
      M.Transfer_Direct (A, B, Entries, 2, Handles, Items, R);
      Check (R.Status = M.Target_Refused and then R.Target_Why = ABI.Limit_Reached,
             "direct: a full requester table refuses");
      Check (State (A, E1) = T.Current and then T.Live_Count (A) = Live_A
             and then T.Live_Count (B) = 0,
             "direct: a refusal leaves both tables as they were");
      T.Release_All (B);

      T.Configure (B, 2, T.Default_Limit);
      M.Transfer_Direct (A, B, Entries, 2, Handles, Items, R);
      Check (R.Status = M.Transferred, "direct: transferred");
      --  Review HC-1: no in-between state. The move left the replier in
      --  the step that installed it, so a sibling of the requester that
      --  moves it on cannot leave a second copy in the replier.
      Check (State (A, E1) = T.Stale and then State (A, E2) = T.Current
             and then T.Live_Count (A) = Live_A - 1,
             "direct: the move left the replier in the same step, the copy's source stays");
      Check (Item (B, T.To_Word (Handles (1))) = Cap (CAP_ENDPOINT, READ_WRITE, 31)
             and then Item (B, T.To_Word (Handles (2))).rights = READ_ONLY,
             "direct: both arrive in the requester");
      T.Release_All (A);
      T.Release_All (B);
   end Test_Direct;

   ---------------------------------------------------------------------------
   -- A whole message: Max_Message_Handles moves, from one table to another.
   procedure Test_Full_Message is
      A, B    : T.Table;
      Words   : array (Handle_Index) of Unsigned_64;
      Entries : Entry_Array := No_Entries;
      Items   : Bundle;
      Handles : M.Handle_Array;
      R       : M.Direct_Result;
   begin
      for K in Handle_Index loop
         Words (K) := Insert (A, Cap (CAP_ENDPOINT, READ_WRITE, Unsigned_64 (100 + K)));
         Entries (K) := Move (Words (K));
      end loop;
      --  The receiver's table is at its limit: the meeting is refused and
      --  every handle is still the sender's, usable; then room is made and
      --  the meeting moves them all.
      T.Configure (B, 2, (Kind => T.Bounded, Most => 10));
      M.Transfer_Direct (A, B, Entries, Max_Message_Handles, Handles, Items, R);
      Check (R.Status = M.Target_Refused and then T.Live_Count (B) = 0
             and then (for all K in Handle_Index => State (A, Words (K)) = T.Current),
             "full message: a refused meeting leaves every handle in the sender");
      T.Release_All (B);
      T.Configure (B, 2, T.Default_Limit);
      M.Transfer_Direct (A, B, Entries, Max_Message_Handles, Handles, Items, R);
      Check (R.Status = M.Transferred and then T.Live_Count (A) = 0
             and then T.Live_Count (B) = T.Slot_Count (Max_Message_Handles),
             "full message: every handle arrived and left the sender");
      Check (Item (B, T.To_Word (Handles (Max_Message_Handles))) =
               Cap (CAP_ENDPOINT, READ_WRITE, 100 + Max_Message_Handles),
             "full message: order kept");
      T.Release_All (A);
      T.Release_All (B);
   end Test_Full_Message;

   ---------------------------------------------------------------------------
   -- The whole path at kernel geometry (Message_Path, contracts checked):
   -- taken, refused by a full receiver, and not taken.
   procedure Test_Path is
      package KT renames Kernel_Tables;
      use type KT.Handle_Check;
      use type KT.Slot_Base;
      A, B    : KT.Table;
      W       : Unsigned_64;
      Entries : Entry_Array := No_Entries;
      Handles : Kernel.Handle_Array;
      Met     : Boolean;
      R       : KT.Insert_Result;
   begin
      KT.Insert (A, Cap (CAP_ENDPOINT, READ_WRITE, 51), R);
      W := KT.To_Word (R.Opened_Handle);
      Entries (1) := Move (W);
      --  A full receiver refuses the meeting: the sender keeps it, usable.
      KT.Configure (B, 2, (Kind => KT.Bounded, Most => 1));
      KT.Insert (B, Cap (CAP_PROCESS, READ_WRITE, 52), R);
      Message_Path.Meet (A, B, Entries, 1, Message_Path.Sibling_Insert,
                         Cap (CAP_PROCESS, READ_WRITE, 53), Handles, Met);
      Check (not Met and then KT.Check (A, KT.From_Word (W)) = KT.Current,
             "path: a meeting the receiver refused: still in the sender");
      KT.Release_All (B);
      KT.Configure (B, 2, KT.Default_Limit);
      --  Bound by a sibling before the meeting: refused, still the sender's.
      Message_Path.Meet (A, B, Entries, 1, Message_Path.Sibling_Bind,
                         Cap (CAP_PROCESS, READ_WRITE, 53), Handles, Met);
      Check (not Met and then KT.Check (A, KT.From_Word (W)) = KT.Current,
             "path: a handle bound before the meeting stays with its holder");
      KT.Release_All (A);
      KT.Insert (A, Cap (CAP_ENDPOINT, READ_WRITE, 51), R);
      W := KT.To_Word (R.Opened_Handle);
      Entries (1) := Move (W);
      Message_Path.Meet (A, B, Entries, 1, Message_Path.None,
                         Cap (CAP_PROCESS, READ_WRITE, 53), Handles, Met);
      Check (Met and then KT.Check (A, KT.From_Word (W)) = KT.Stale
             and then KT.Check (B, Handles (1)) = KT.Current,
             "path: met: in the receiver only");
      --  Closed by a sibling before the meeting: refused, nothing arrives.
      KT.Insert (A, Cap (CAP_ENDPOINT, READ_WRITE, 54), R);
      W := KT.To_Word (R.Opened_Handle);
      Entries (1) := Move (W);
      Message_Path.Meet (A, B, Entries, 1, Message_Path.Sibling_Close,
                         Cap (CAP_PROCESS, READ_WRITE, 53), Handles, Met);
      Check (not Met and then KT.Live_Count (B) = 1,
             "path: a handle closed before the meeting is not sent");
      KT.Release_All (A);
      KT.Release_All (B);
   end Test_Path;

   ---------------------------------------------------------------------------
   -- Review HC-1, the reviewer's sequence (review-h1c1/demo/withdraw_dup):
   -- a reply moves a handle into the requester, a sibling of the requester
   -- moves it on to a third table. The replier must not hold it again. On
   -- bb940df97 the reply waited in flight in the replier and an undelivered
   -- one was withdrawn after the sibling's stage: the replier and the
   -- third table both held it. Then each requester step, through
   -- Message_Path (contracts checked) at kernel geometry.
   procedure Test_Reply_Path is
      package KT renames Kernel_Tables;
      use type KT.Handle_Check;
      use type KT.Slot_Base;
      A, B, C   : KT.Table;
      W         : Unsigned_64;
      Entries   : Entry_Array := No_Entries;
      Handles   : Kernel.Handle_Array;
      Forwarded : Kernel.Handle_Array;
      Replied   : Boolean;
      Onward    : Boolean;
      R         : KT.Insert_Result;
   begin
      for Step in Message_Path.Requester_Step loop
         KT.Insert (A, Cap (CAP_ENDPOINT, READ_WRITE, 61), R);
         W := KT.To_Word (R.Opened_Handle);
         Entries (1) := Move (W);
         Message_Path.Reply_Then_Use
           (A, B, C, Entries, 1, Step, Handles, Forwarded, Replied, Onward);
         Check (Replied and then KT.Check (A, KT.From_Word (W)) = KT.Stale,
                "reply (" & Step'Image & "): the replier no longer holds it");
         case Step is
            when Message_Path.Keep =>
               Check (KT.Check (B, Handles (1)) = KT.Current and then not Onward,
                      "reply: kept by the requester only");
            when Message_Path.Close_First =>
               Check (KT.Check (B, Handles (1)) = KT.Stale and then not Onward,
                      "reply: closed by the requester: held nowhere");
            when Message_Path.Forward_First =>
               Check (Onward and then KT.Check (B, Handles (1)) = KT.Stale
                      and then KT.Check (C, Forwarded (1)) = KT.Current
                      and then KT.Live_Count (A) = 0,
                      "reply: forwarded: in the third table only (the reviewer's duplicate)");
         end case;
      end loop;
      KT.Release_All (A);
      KT.Release_All (B);
      KT.Release_All (C);
   end Test_Reply_Path;

   ---------------------------------------------------------------------------
   -- Review HC-2: a handle bound to its holder never moves, in either
   -- order of bind and stage (the forced interleavings of the two-thread
   -- race); a bound handle may still be copied with Grant and closed.
   procedure Test_Bound is
      package KT renames Kernel_Tables;
      use type KT.Handle_Check;
      use type KT.Slot_Base;
      A, B    : KT.Table;
      W, G    : Unsigned_64;
      Entries : Entry_Array := No_Entries;
      C       : Kernel.Check_Result;
      Handles : Kernel.Handle_Array;
      Bound   : Boolean;
      Arrived : Boolean;
      R       : KT.Insert_Result;
      Removed : KT.Remove_Result;
   begin
      KT.Insert (A, Cap (CAP_DEVICE_MEM, GRANT_RW, 71), R);
      W := KT.To_Word (R.Opened_Handle);
      --  Bound first (the map's lookup won): the move is refused, named.
      Message_Path.Bind_And_Send (A, B, W, True, Handles, Bound, Arrived);
      Check (Bound and then not Arrived
             and then KT.Check (A, KT.From_Word (W)) = KT.Current
             and then KT.Is_Bound (A, KT.Slot_Of (KT.From_Word (W))),
             "bound: bound first, the move is refused and it stays");
      Entries (1) := Move (W);
      C := Kernel.Check_Batch (A, Entries, 1);
      Check (not C.OK and then C.Why = ABI.Bound_To_Holder and then C.At_Entry = 1,
             "bound: the refusal is Bound_To_Holder at its entry");
      --  A copy of a bound handle (it has Grant) is allowed and unbound.
      Entries (1) := Copy (W, ABI.Right_Read);
      C := Kernel.Check_Batch (A, Entries, 1);
      Check (C.OK, "bound: a copy with Grant still goes");
      --  Closing a bound handle frees its slot unbound.
      KT.Close (A, KT.From_Word (W), Removed);
      KT.Insert (A, Cap (CAP_DEVICE_MEM, GRANT_RW, 72), R);
      G := KT.To_Word (R.Opened_Handle);
      Check (KT.Slot_Of (KT.From_Word (G)) = KT.Slot_Of (KT.From_Word (W))
             and then not KT.Is_Bound (A, KT.Slot_Of (KT.From_Word (G))),
             "bound: the slot's next occupant is not bound");
      --  Moved first (the meeting won): the map's lookup finds it gone and
      --  binds nothing; it arrives unbound.
      Message_Path.Bind_And_Send (A, B, G, False, Handles, Bound, Arrived);
      Check (not Bound and then Arrived
             and then KT.Check (A, KT.From_Word (G)) = KT.Stale
             and then not KT.Is_Bound (B, KT.Slot_Of (Handles (1))),
             "bound: moved first, nothing is bound and the move goes");
      KT.Release_All (A);
      KT.Release_All (B);
   end Test_Bound;

   ---------------------------------------------------------------------------
   -- Review N4: a meeting into slots the receiver reserved before it
   -- blocked needs no page and is never refused for room; the reservation
   -- falls by the handles that came, and a refused entry leaves it whole.
   procedure Test_Reserved is
      A, B    : T.Table;
      E1, E2  : Unsigned_64;
      Entries : Entry_Array := No_Entries;
      Handles : M.Handle_Array;
      Items   : Bundle;
      R       : M.Direct_Result;
      St      : T.Reserve_Status;
      Ignore  : Unsigned_64;
      use type T.Reserve_Status;
   begin
      Fake_Pages.Reset;
      E1 := Insert (A, Cap (CAP_ENDPOINT, READ_WRITE, 51));
      E2 := Insert (A, Cap (CAP_ENDPOINT, GRANT_RW, 52));
      T.Configure (B, 2, T.Default_Limit);
      -- The receiver's first leaf is full of its own entries.
      for K in 1 .. T.Entries_Per_Leaf loop
         Ignore := Insert (B, Cap (CAP_PROCESS, READ_WRITE, Unsigned_64 (K)));
      end loop;
      T.Reserve (B, 2, St);
      Check (St = T.Held and then T.Reserved (B) = 2, "reserved: two slots held");
      Entries (1) := Move (E1);
      Entries (2) := Copy (E2, ABI.Right_Read);
      -- A bad entry: refused, the reservation stays whole.
      Entries (3) := Move (16#7777_0000_0001#);
      M.Transfer_Direct (A, B, Entries, 3, Handles, Items, R, Reserved => False);
      Check (R.Status = M.Entry_Refused, "reserved: a bad entry is refused");
      Check (T.Reserved (B) = 2, "reserved: a refusal keeps the reservation");
      Fake_Pages.Set_Budget (0);   -- no page from here on
      M.Transfer_Direct (A, B, Entries, 2, Handles, Items, R, Reserved => True);
      Fake_Pages.Clear_Budget;
      Check (R.Status = M.Transferred, "reserved: transferred with no page available");
      Check (T.Reserved (B) = 0 and then T.Live_Count (B) = T.Entries_Per_Leaf + 2,
             "reserved: the reservation is used by exactly the handles that came");
      Check (State (A, E1) = T.Stale and then State (A, E2) = T.Current,
             "reserved: the move left the sender, the copy's source stays");
      T.Release_All (A);
      T.Release_All (B);
   end Test_Reserved;

begin
   Test_Decoding;
   Test_Decisions;
   Test_Meet;
   Test_Install;
   Test_Install_Out_Of_Memory;
   Test_Direct;
   Test_Full_Message;
   Test_Path;
   Test_Reply_Path;
   Test_Bound;
   Test_Reserved;
   Check (Capability_Derivation.Travels (Cap (CAP_ENDPOINT, NO_RIGHTS, 1)),
          "an endpoint travels");
   if Failures = 0 then
      Put_Line ("capability-transfer: PASS (" & Checks'Image & " checks)");
   else
      Put_Line ("capability-transfer: FAIL" & Failures'Image & " of" & Checks'Image);
      raise Program_Error;
   end if;
end Main;
