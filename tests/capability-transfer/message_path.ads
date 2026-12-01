--  The whole path of a message's moved handles, at kernel geometry
--  (IPC-013 H1, IPC revision 2 S2; reviews C1, HC-1, HC-2). Proved at
--  level 2:
--
--  * a meeting (a call or a Send and its receiver, IPC revision 2): the
--    handles stay in the sender's table, usable, until the meeting; there
--    Transfer_Direct moves them, all or none, so each moved handle is in
--    exactly one of the two tables before and after, and both are live
--    holders: no capability is ever without one. Whatever another thread
--    of the sender did before the meeting (closed or bound a handle,
--    received a new one) the meeting either refuses (nothing moves) or
--    moves exactly what is current;
--  * a reply: once Transfer_Direct moves a handle the replier never holds
--    it again, and the requester's next step (keep it, close it, forward
--    it to a third table) leaves it in at most one table, exactly one
--    unless closed. There is no undo step: the kernel decides delivery
--    before the reply moves anything (review HC-1);
--  * a bound handle (Tables.Bind, the kernel's map/route/reservation
--    lookup) is never moved, in either order: bound first, the meeting is
--    refused; moved first, the bind finds nothing current to bind.
--
--  Each step is the operation the kernel runs under the endpoint's and both
--  table locks (Process.IPC meet, replyWithHandlesIn;
--  Process_Capabilities.Bind). Assumed, not proved: that the glue calls
--  them in this order under those locks (regression-tested by async-ipc's
--  handle cases).
pragma Ada_2022;
pragma Unevaluated_Use_Of_Old (Allow);
with Interfaces; use Interfaces;
with Capabilities;
with Capability_Transfer; use Capability_Transfer;
with Test_Transfer;

package Message_Path with SPARK_Mode is
   package T renames Test_Transfer.Kernel_Tables;
   package M renames Test_Transfer.Kernel;
   use type T.Handle_Check;
   use type T.Slot_Base;

   use type T.Model_Array;
   use type M.Direct_Status;

   --  Tab holds the entry H names.
   function Held (Tab : T.Table; H : T.Handle) return Boolean is
     (T.Check (Tab, H) = T.Current)
   with Ghost;

   --  The sender still has it.
   function In_Sender (From : T.Table; Word : Unsigned_64) return Boolean is
     (Held (From, T.From_Word (Word)))
   with Ghost;

   --  The receiver has it (only once it arrived).
   function In_Receiver
     (To : T.Table; Handle : T.Handle; Arrived : Boolean) return Boolean
   is (Arrived and then T.Check (To, Handle) = T.Current)
   with Ghost;

   function Exactly_Once
     (From, To : T.Table; Word : Unsigned_64; Handle : T.Handle; Arrived : Boolean)
      return Boolean
   is (In_Sender (From, Word) /= In_Receiver (To, Handle, Arrived))
   with Ghost;

   --  Every move of the first N, each in exactly one place.
   function All_Once
     (From, To : T.Table; Entries : Entry_Array; N : Handle_Count;
      Handles : M.Handle_Array; Arrived : Boolean) return Boolean
   is (for all K in 1 .. N =>
         (if Entries (K).Mode = Move
          then Exactly_Once (From, To, Entries (K).Source, Handles (K), Arrived)))
   with Ghost;

   ---------------------------------------------------------------------------
   --  A meeting (IPC revision 2, S2). Before it, another thread of the
   --  sender may act on the first entry's handle (close it, bind it) or
   --  receive a handle (Other) into the table; then the meeting moves the
   --  handles, or is refused and moves nothing.
   ---------------------------------------------------------------------------
   type Interference is (None, Sibling_Close, Sibling_Bind, Sibling_Insert);

   procedure Meet
     (From, To : in out T.Table;
      Entries  : Entry_Array;
      N        : Handle_Count;
      Before   : Interference;
      Other    : Capabilities.Capability;
      Handles  : out M.Handle_Array;
      Met      : out Boolean)
   with
     Pre  => T.Valid (From) and then T.Valid (To) and then N >= 1,
     Post => T.Valid (From) and then T.Valid (To)
             --  Met: each move in exactly one place, the receiver's; not
             --  met: nothing arrived (and Transfer_Direct changed neither
             --  table).
             and then (if Met then
                          All_Once (From, To, Entries, N, Handles, True)
                          and then (for all K in 1 .. N =>
                             (if Entries (K).Mode = Move
                              then not In_Sender (From, Entries (K).Source)
                                   and then In_Receiver (To, Handles (K), True)))
                       else T.Live_Count (To) = T.Live_Count (To)'Old);

   ---------------------------------------------------------------------------
   --  A reply (review HC-1): delivery was decided, so Transfer_Direct is
   --  the whole step. Then the requester keeps the first handle, closes
   --  it, or forwards it (moved) to Third.
   ---------------------------------------------------------------------------
   type Requester_Step is (Keep, Close_First, Forward_First);

   --  The requester's handle the step acts on: Handles (1), or for a
   --  forward the handle its word names (the sibling knows the word).
   function Acted_On (Step : Requester_Step; H : T.Handle) return T.Handle is
     (if Step = Forward_First then T.From_Word (T.To_Word (H)) else H)
   with Ghost;

   --  How many of Requester (under H) and Third (under F, once Onward)
   --  hold it.
   function Holders
     (Requester, Third : T.Table; H, F : T.Handle; Onward : Boolean) return Natural
   is ((if Held (Requester, H) then 1 else 0)
       + (if Onward and then Held (Third, F) then 1 else 0))
   with Ghost;

   procedure Reply_Then_Use
     (Replier, Requester, Third : in out T.Table;
      Entries   : Entry_Array;
      N         : Handle_Count;
      Step      : Requester_Step;
      Handles   : out M.Handle_Array;
      Forwarded : out M.Handle_Array;
      Replied   : out Boolean;
      Onward    : out Boolean)
   with
     Pre  => T.Valid (Replier) and then T.Valid (Requester) and then T.Valid (Third)
             and then N >= 1,
     Post => T.Valid (Replier) and then T.Valid (Requester) and then T.Valid (Third)
             and then
             (if Replied then
                --  The replier never holds a handle it moved.
                (for all K in 1 .. N =>
                   (if Entries (K).Mode = Move
                    then not In_Sender (Replier, Entries (K).Source)))
                --  The first is in at most one table: exactly one when kept
                --  or forwarded, none when the requester closed it.
                and then Holders (Requester, Third, Acted_On (Step, Handles (1)),
                                  Forwarded (1), Onward) <= 1
                and then (if Step = Keep or else Onward
                          then Holders (Requester, Third, Acted_On (Step, Handles (1)),
                                        Forwarded (1), Onward) = 1)
                and then (if Step = Close_First
                          then Holders (Requester, Third, Handles (1), Forwarded (1), Onward) = 0)
              else
                not Onward
                and then T.Model (Replier) = T.Model (Replier)'Old);

   ---------------------------------------------------------------------------
   --  A bound handle never moves (review HC-2), whichever comes first: the
   --  kernel's binding lookup (Bind_First) or the meeting.
   ---------------------------------------------------------------------------
   --  The kernel's binding lookup: bind the entry Word names if it is
   --  current (Process_Capabilities.Bind; a moved one is not found).
   procedure Bind_If_Current (Tab : in out T.Table; Word : Unsigned_64; Bound : out Boolean)
   with
     Pre  => T.Valid (Tab),
     Post => T.Valid (Tab)
             and then Bound = (T.Check (Tab, T.From_Word (Word))'Old = T.Current)
             and then T.Check (Tab, T.From_Word (Word)) = T.Check (Tab, T.From_Word (Word))'Old
             and then T.High_Water (Tab) = T.High_Water (Tab)'Old
             and then T.Live_Count (Tab) = T.Live_Count (Tab)'Old
             and then (if Bound
                       then T.Bound_Set (T.Model (Tab)'Old, T.Model (Tab),
                                         T.Slot_Of (T.From_Word (Word)))
                            and then T.Is_Bound (Tab, T.Slot_Of (T.From_Word (Word)))
                       else T.Model (Tab) = T.Model (Tab)'Old);

   procedure Bind_And_Send
     (From, To   : in out T.Table;
      Word       : Unsigned_64;
      Bind_First : Boolean;
      Handles    : out M.Handle_Array;
      Bound      : out Boolean;
      Arrived    : out Boolean)
   with
     Pre  => T.Valid (From) and then T.Valid (To),
     Post => T.Valid (From) and then T.Valid (To)
             --  Never both: a handle bound to its holder never moves.
             and then not (Bound and then Arrived)
             and then (if Bound then T.Check (From, T.From_Word (Word)) = T.Current);
end Message_Path;
