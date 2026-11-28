-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Request credits (docs/ipc-delivery.md, "Requests travel in per-capability
-- queues with credits"): one class of a receiver's queue, one small ring
-- per sending process.
--
-- @description
-- Every sending process has its own ring of Each entries at the receiver,
-- indexed directly by its process number (no search):
--   - an admitted message always has a place (nothing accepted is dropped);
--   - a sender under its credit is always admitted, however much the others
--     send (a flooder exhausts only its own ring);
--   - a sender at its credit is told Busy and keeps its message;
--   - Take serves senders round-robin from the one after the last served,
--     so a busy sender delays another by at most one message per turn;
--     each sender's messages stay in order.
-- A ring holds one life of its sender (Generation); a sender that ended
-- is forgotten before its process number is reused.
--
-- This models indices only: the kernel keeps the messages in storage of
-- Each entries per sender, entry (Sender, position). KERN-003 (dynamic
-- processes) replaces the direct index with a per-receiver table.
-------------------------------------------------------------------------------
with Interfaces; use Interfaces;

package Kernel_Credits with
    SPARK_Mode => On
is
    Maximum_Senders : constant := 255;
    subtype Sender is Positive range 1 .. Maximum_Senders;

    Maximum_Credit : constant := 64;
    subtype Credit is Positive range 1 .. Maximum_Credit;
    subtype Position is Natural range 0 .. Maximum_Credit - 1;
    subtype Queued_Count is Natural range 0 .. Maximum_Credit;
    -- How far past a ring's oldest message a mark can count (finite, so the
    -- contracts stay executable in the hosted tests).
    subtype Mark_Offset is Unsigned_64 range 0 .. Maximum_Credit;

    type Sender_Ring is record
        Generation : Unsigned_64 := 0;
        Head       : Position := 0;
        Count      : Queued_Count := 0;
        -- How many messages were ever taken from this ring (modular). The
        -- message at Head is number Taken, the last Taken + Count - 1: a
        -- mark (Mark_Now) names the point between two messages.
        Taken      : Unsigned_64 := 0;
    end record;
    type Ring_Array is array (Sender) of Sender_Ring;

    -- Which rings hold anything, one bit per sender (sender S is bit
    -- (S - 1) mod 64 of word (S - 1) / 64): finding the next is a
    -- count-trailing-zeros, not a scan.
    Bits_Per_Word : constant := 64;
    subtype Word_Index is Natural range 0 .. 3;
    subtype Bit_Index is Natural range 0 .. Bits_Per_Word - 1;
    type Sender_Bits is array (Word_Index) of Unsigned_64;

    function Word_Of (S : Sender) return Word_Index is ((S - 1) / Bits_Per_Word);
    function Bit_Of (S : Sender) return Bit_Index is ((S - 1) mod Bits_Per_Word);
    function Mask (B : Bit_Index) return Unsigned_64 is (Shift_Left (1, B));
    function Is_Set (W : Sender_Bits; S : Sender) return Boolean is
      ((W (Word_Of (S)) and Mask (Bit_Of (S))) /= 0);

    -- The index of X's lowest set bit: the processor's count-trailing-
    -- zeros (GCC's __builtin_ctzll). Its contract is assumed, not proved:
    -- it states what the instruction does.
    function Trailing_Zeros (X : Unsigned_64) return Integer
      with Import, Convention => Intrinsic, External_Name => "__builtin_ctzll",
           Global => null,
           Pre  => X /= 0,
           Post => Trailing_Zeros'Result in Bit_Index and then
                   (X and Mask (Trailing_Zeros'Result)) /= 0 and then
                   (for all B in Bit_Index =>
                      (if B < Trailing_Zeros'Result then (X and Mask (B)) = 0));

    type Receiver_State is record
        Each     : Credit := 1;
        Rings    : Ring_Array;
        -- Which rings hold anything (Count > 0).
        Nonempty : Sender_Bits := (others => 0);
        -- Where Take looks first: the sender after the last one served.
        Cursor   : Sender := Sender'First;
    end record;

    -- Bit 63 of word 3 would be sender 256, which does not exist.
    Last_Word_Unused : constant Unsigned_64 := Mask (Bits_Per_Word - 1);

    function Valid (R : Receiver_State) return Boolean is
      ((for all S in Sender =>
          R.Rings (S).Count <= R.Each and then
          R.Rings (S).Head < R.Each and then
          Is_Set (R.Nonempty, S) = (R.Rings (S).Count > 0))
       and then (R.Nonempty (Word_Index'Last) and Last_Word_Unused) = 0);

    function Empty (R : Receiver_State) return Boolean is
      (for all W in Word_Index => R.Nonempty (W) = 0);

    -- Where a sender's message at At_Position lives, in its Each entries.
    function Entry_Of (R : Receiver_State; From : Sender; At_Position : Position)
      return Natural is
      ((From - 1) * R.Each + At_Position)
      with Pre => At_Position < R.Each;

    -- The point after From's last admitted message: a synchronous call
    -- records it when it starts waiting (IPC revision 2, S2 review N1).
    function Mark_Now (R : Receiver_State; From : Sender) return Unsigned_64 is
      (R.Rings (From).Taken + Unsigned_64 (R.Rings (From).Count));

    -- How many of From's queued messages were admitted before Mark: the
    -- oldest ones, at the head of its ring. A mark recorded by Mark_Now
    -- counts exactly the messages queued then that are still queued; later
    -- messages never count (Admit), and each take of one of From's
    -- messages, by Take or Take_Before, counts one less.
    function Earlier_In (Ring : Sender_Ring; Mark : Unsigned_64) return Queued_Count is
      (if Mark - Ring.Taken <= Unsigned_64 (Ring.Count)
       then Queued_Count (Mark - Ring.Taken) else 0);
    function Earlier (R : Receiver_State; From : Sender; Mark : Unsigned_64) return Queued_Count is
      (Earlier_In (R.Rings (From), Mark));

    -- The ordering, for any take of a ring's oldest message (Take or
    -- Take_Before): every mark with messages before it has one fewer.
    procedure Lemma_One_Taken (Old_Ring, New_Ring : Sender_Ring; Mark : Unsigned_64)
      with Ghost,
           Pre  => Old_Ring.Count > 0
                   and then New_Ring.Taken = Old_Ring.Taken + 1
                   and then New_Ring.Count = Old_Ring.Count - 1,
           Post => (if Earlier_In (Old_Ring, Mark) > 0 then
                      Earlier_In (New_Ring, Mark) = Earlier_In (Old_Ring, Mark) - 1);

    -- An admitted message comes after every mark made before it: those
    -- marks count as many messages as before.
    procedure Lemma_All_Admitted (Old_Ring, New_Ring : Sender_Ring)
      with Ghost,
           Pre  => New_Ring.Taken = Old_Ring.Taken
                   and then Old_Ring.Count < Maximum_Credit
                   and then New_Ring.Count = Old_Ring.Count + 1,
           Post => (for all D in Mark_Offset =>
                      (if D <= Unsigned_64 (Old_Ring.Count) then
                         Earlier_In (New_Ring, Old_Ring.Taken + D) =
                           Earlier_In (Old_Ring, Old_Ring.Taken + D)));

    -- In place (the state is large: no temporary on a kernel stack).
    procedure Initialize (R : in out Receiver_State; Each : Credit)
      with Post => Valid (R) and then R.Each = Each and then Empty (R);

    type Admit_Result is (Admitted, Busy);

    -- From (this life) sends a message. Admitted: keep it at At_Position of
    -- From's ring. Busy: From's ring is full, or holds an earlier life's
    -- messages (it is forgotten when that life ends).
    procedure Admit
      (R : in out Receiver_State; From : Sender; Generation : Unsigned_64;
       At_Position : out Position; Result : out Admit_Result)
      with Pre  => Valid (R),
           Post => Valid (R) and then R.Each = R'Old.Each and then
                   (if Result = Admitted then
                      At_Position < R.Each and then
                      R.Rings (From).Count = R'Old.Rings (From).Count + 1 and then
                      R.Rings (From).Generation = Generation and then
                      R.Rings (From).Taken = R'Old.Rings (From).Taken and then
                      At_Position = (R'Old.Rings (From).Head + R'Old.Rings (From).Count)
                                      mod R.Each and then
                      -- A later message never counts as before an earlier mark.
                      (for all D in Mark_Offset =>
                         (if D <= Unsigned_64 (R'Old.Rings (From).Count) then
                            Earlier (R, From, R'Old.Rings (From).Taken + D) =
                              Earlier (R'Old, From, R'Old.Rings (From).Taken + D)))
                    else R = R'Old) and then
                   -- Every other sender's ring is untouched.
                   (for all S in Sender => (if S /= From then R.Rings (S) = R'Old.Rings (S))) and then
                   -- Isolation: a sender under its credit is admitted.
                   (if R'Old.Rings (From).Count < R'Old.Each and then
                       (R'Old.Rings (From).Count = 0 or else
                        R'Old.Rings (From).Generation = Generation)
                    then Result = Admitted);

    -- The receiver takes the next message, round-robin across senders.
    procedure Take
      (R : in out Receiver_State; From : out Sender; At_Position : out Position;
       Found : out Boolean)
      with Pre  => Valid (R),
           Post => Valid (R) and then R.Each = R'Old.Each and then
                   Found = not Empty (R'Old) and then
                   (if Found then
                      R'Old.Rings (From).Count > 0 and then
                      At_Position = R'Old.Rings (From).Head and then
                      R.Rings (From).Count = R'Old.Rings (From).Count - 1 and then
                      -- The oldest message went: one fewer before every mark
                      -- that had one (Lemma_One_Taken).
                      R.Rings (From).Taken = R'Old.Rings (From).Taken + 1 and then
                      (for all S in Sender =>
                         (if S /= From then R.Rings (S) = R'Old.Rings (S)))
                    else R.Rings = R'Old.Rings);

    -- The receiver takes From's next message if it was admitted before
    -- Mark: a sender's messages before its synchronous call are taken
    -- before the call, and none after it (S0's per-sender order; S2 review
    -- 5 and N1). Not found: every message admitted before Mark has been
    -- taken, so the call is next. The round-robin cursor stays; no other
    -- ring changes.
    procedure Take_Before
      (R : in out Receiver_State; From : Sender; Mark : Unsigned_64;
       At_Position : out Position; Found : out Boolean)
      with Pre  => Valid (R),
           Post => Valid (R) and then R.Each = R'Old.Each and then
                   Found = (Earlier (R'Old, From, Mark) > 0) and then
                   (if Found then
                      At_Position = R'Old.Rings (From).Head and then
                      R.Rings (From).Count = R'Old.Rings (From).Count - 1 and then
                      R.Rings (From).Taken = R'Old.Rings (From).Taken + 1 and then
                      R.Rings (From).Generation = R'Old.Rings (From).Generation and then
                      Earlier (R, From, Mark) = Earlier (R'Old, From, Mark) - 1 and then
                      (for all S in Sender =>
                         (if S /= From then R.Rings (S) = R'Old.Rings (S)))
                    else R = R'Old);

    -- From ended: its ring and what it held go (no one can be answered).
    procedure Forget (R : in out Receiver_State; From : Sender)
      with Pre  => Valid (R),
           Post => Valid (R) and then R.Each = R'Old.Each and then
                   R.Rings (From).Count = 0 and then
                   (for all S in Sender => (if S /= From then R.Rings (S) = R'Old.Rings (S)));

end Kernel_Credits;
