pragma Ada_2022;
with Ada.Unchecked_Deallocation;
with CuBit.Atomics;
with CuBit.Console_Lines;
with CuBit.Futex_Locks;
with CuBit.Logging;
with CuBit.Messages;
with CuBit.Handles.Startup;
with CuBit.Introductions;
with CuBit.Process_Calls;
with CuBit.Waits;

package body CuBit.Console_Route is
   package Lines renames CuBit.Console_Lines;
   use type Logs.Severity;

   type Route_State is (Off, Awaiting, Bound);
   State : Route_State := Off;

   Writer      : CuBit.Logging.Publisher := CuBit.Logging.Awaiting_Grant;
   Framer      : Lines.Framer;
   --  Lock order DAG: Writer_Lock -> Guard (only in Attach when moving
   --  queued records out of Guard). Guard is never held across Logging IPC.
   Guard       : CuBit.Futex_Locks.Mutex;
   Writer_Lock : CuBit.Futex_Locks.Mutex;
   --  This thread is inside the route: a debugPrint it causes now is counted,
   --  not published.
   Inside : Boolean := False with Thread_Local_Storage;

   --  Records lost here (the ring's own sheds are the Writer's), and those
   --  of them lost while queued, reported as a gap when the queue drains.
   Losses       : aliased Unsigned_64 := 0;
   Queue_Losses : Unsigned_64 := 0;

   --  The queue: encoded records, oldest first.
   type Node;
   type Node_Access is access Node;
   type Byte_Array is array (Positive range <>) of Unsigned_8;
   type Node (Used : Logs.Wire_Count) is record
      Next  : Node_Access;
      Bytes : Byte_Array (1 .. Used);
   end record;
   procedure Free is new Ada.Unchecked_Deallocation (Node, Node_Access);
   Head, Tail   : Node_Access;
   Queued_Bytes : Natural := 0;

   procedure Lose (Queued : Boolean := False);
   procedure Enqueue (Value : Logs.Log_Record);
   procedure Drain_Detached (Q_Head : in out Node_Access; Q_Losses : Unsigned_64);
   procedure Emit_Line_Text (Text : String; State_Snapshot : Route_State);
   procedure Sink (Text : String);
   procedure Attach_Introduced (Value : CuBit.Handles.Endpoint);
   --  CuBit.Logging's announcements through the route (Set_Route).
   procedure Logging_Emit (Value : Logs.Log_Record; Accepted : out Boolean);
   procedure Logging_Flush (Drained : out Boolean);
   function Logging_Minimum return Logs.Severity;

   procedure Lose (Queued : Boolean := False) is
      Old_Val : Unsigned_64 := CuBit.Atomics.Load_64 (Losses'Address, CuBit.Atomics.Relaxed);
   begin
      while Old_Val < Unsigned_64'Last loop
         exit when CuBit.Atomics.Compare_Exchange_64
           (Losses'Address, Old_Val, Old_Val + 1,
            CuBit.Atomics.Relaxed, CuBit.Atomics.Relaxed);
      end loop;
      if Queued and then Queue_Losses < Unsigned_64'Last then
         Queue_Losses := Queue_Losses + 1;
      end if;
   end Lose;

   function Mark (Value : Logs.Log_Record) return Logs.Decoded is
     (Logs.With_Field (Value, Lines.Console_Field, Logs.Truth, 1));

   --  Under Guard.
   procedure Enqueue (Value : Logs.Log_Record) is
      Bytes : Logs.Wire_Buffer;
      Used  : Logs.Wire_Count;
      Item  : Node_Access;
   begin
      Logs.Encode (Value, Bytes, Used);
      if Used > Maximum_Queued_Bytes - Queued_Bytes then
         Lose (Queued => True);
         return;
      end if;
      --  CuAlloc may refuse (memory exhausted): the record is lost and
      --  counted, the caller goes on, and the lock is still released.
      begin
         Item := new Node (Used);
      exception
         when Storage_Error =>
            Lose (Queued => True);
            return;
      end;
      for I in 1 .. Used loop
         Item.Bytes (I) := Bytes (I);
      end loop;
      if Tail = null then
         Head := Item;
      else
         Tail.Next := Item;
      end if;
      Tail := Item;
      Queued_Bytes := Queued_Bytes + Used;
   end Enqueue;

   --  "console: N records lost before logging started (queue full)", made
   --  in a fixed buffer (no secondary stack: netstack and libc use this).
   procedure Gap_Line (Count : Unsigned_64; Made : out Logs.Decoded);
   procedure Gap_Line (Count : Unsigned_64; Made : out Logs.Decoded) is
      Before : constant String := "console: ";
      After  : constant String := " records lost before logging started (queue full)";
      Digits_Of_Count : constant := 20;   --  Unsigned_64'Last has 20
      Number : String (1 .. Digits_Of_Count);
      First  : Positive range 1 .. Digits_Of_Count := Digits_Of_Count;
      Value  : Unsigned_64 := Count;
      Text   : Lines.Line_Buffer;
      Used   : Natural := 0;
   begin
      for I in reverse Number'Range loop
         Number (I) := Character'Val (Character'Pos ('0') + Natural (Value mod 10));
         First := I;
         Value := Value / 10;
         exit when Value = 0;
      end loop;
      Text (1 .. Before'Length) := Before;
      Used := Before'Length;
      Text (Used + 1 .. Used + (Digits_Of_Count - First + 1)) := Number (First .. Digits_Of_Count);
      Used := Used + (Digits_Of_Count - First + 1);
      Text (Used + 1 .. Used + After'Length) := After;
      Used := Used + After'Length;
      Made := Logs.Make (Text (1 .. Used), Logs.Warning);
   end Gap_Line;

   --  Under Writer_Lock (Guard unlocked): drain detached queue nodes, then gap.
   procedure Drain_Detached (Q_Head : in out Node_Access; Q_Losses : Unsigned_64) is
      Item     : Node_Access := Q_Head;
      Next     : Node_Access;
      Decoded  : Logs.Decoded;
      Accepted : Boolean;
      Bytes    : Logs.Wire_Buffer := [others => 0];
   begin
      Q_Head := null;
      while Item /= null loop
         Next := Item.Next;
         for I in 1 .. Item.Used loop
            Bytes (I) := Item.Bytes (I);
         end loop;
         Decoded := Logs.Decode (Bytes, Item.Used);
         if Decoded.Success
           and then CuBit.Logging.Wanted (Writer, Logs.Level (Decoded.Value))
         then
            CuBit.Logging.Emit (Writer, Decoded.Value, Accepted);
         end if;
         Free (Item);
         Item := Next;
      end loop;
      if Q_Losses > 0 then
         declare
            Gap : Logs.Decoded;
         begin
            Gap_Line (Q_Losses, Gap);
            if Gap.Success then
               Gap := Logs.With_Field (Gap.Value, "lost", Logs.Unsigned_Integer, Q_Losses);
            end if;
            if Gap.Success then
               CuBit.Logging.Emit (Writer, Gap.Value, Accepted);
            end if;
         end;
      end if;
   end Drain_Detached;

   procedure Emit_Line_Text (Text : String; State_Snapshot : Route_State) is
      Local_Text : String (1 .. Text'Length) := Text;
      Made       : Logs.Decoded;
      Accepted   : Boolean;
   begin
      if Local_Text'Length = 0 then
         return;
      end if;
      if State_Snapshot = Bound
        and then not CuBit.Logging.Wanted (Writer, Logs.Debug)
      then
         return;
      end if;
      Lines.Plain (Local_Text);
      Made := Logs.Make (Local_Text, Logs.Debug);
      if Made.Success then
         Made := Mark (Made.Value);
      end if;
      if not Made.Success then
         Lose;
         return;
      end if;
      if State_Snapshot = Bound then
         CuBit.Futex_Locks.Lock (Writer_Lock);
         CuBit.Logging.Emit (Writer, Made.Value, Accepted);
         CuBit.Futex_Locks.Unlock (Writer_Lock);
      else
         Lose;
      end if;
   end Emit_Line_Text;

   procedure Sink (Text : String) is
      Idx            : Positive := Text'First;
      Complete       : Boolean;
      Text_Copy      : Lines.Line_Buffer;
      Used           : Lines.Line_Length;
      State_Snapshot : Route_State;
   begin
      if Inside then
         Lose;
         return;
      end if;
      Inside := True;
      while Idx <= Text'Last loop
         Complete := False;
         Used := 0;
         CuBit.Futex_Locks.Lock (Guard);
         while Idx <= Text'Last loop
            Lines.Feed (Framer, Text (Idx), Complete);
            Idx := Idx + 1;
            if Complete then
               State_Snapshot := State;
               Used := Lines.Length (Framer);
               if Used > 0 then
                  Lines.Line (Framer, Text_Copy, Used);
               end if;
               Lines.Clear (Framer);
               if State_Snapshot = Awaiting and then Used > 0 then
                  declare
                     Made : Logs.Decoded;
                  begin
                     Lines.Plain (Text_Copy (1 .. Used));
                     Made := Logs.Make (Text_Copy (1 .. Used), Logs.Debug);
                     if Made.Success then
                        Made := Mark (Made.Value);
                     end if;
                     if Made.Success then
                        Enqueue (Made.Value);
                     else
                        Lose;
                     end if;
                  end;
               elsif State_Snapshot = Off and then Used > 0 then
                  Lose;
               end if;
               exit;
            end if;
         end loop;
         CuBit.Futex_Locks.Unlock (Guard);

         if Complete and then Used > 0 and then State_Snapshot = Bound then
            Emit_Line_Text (Text_Copy (1 .. Used), State_Snapshot);
         end if;
      end loop;
      Inside := False;
   end Sink;

   procedure Route_To (Target : Logstore_Handles.Endpoint) is
   begin
      Route_Awaiting;
      Attach (Target);
   end Route_To;

   procedure Route_To (Target : Logstore_Handles.Optional_Endpoint) is
      Started        : Boolean;
      State_Snapshot : Route_State;
   begin
      CuBit.Futex_Locks.Lock (Guard);
      State_Snapshot := State;
      CuBit.Futex_Locks.Unlock (Guard);
      if State_Snapshot /= Off then
         return;
      elsif Target.Present then
         Route_To (Target.Value);
      elsif CuBit.Introductions.Awaitable ("logstore") then
         Route_Awaiting;
         CuBit.Introductions.In_Background ("logstore", Attach_Introduced'Access, Started);
         if not Started then
            Lose;
         end if;
      end if;
   end Route_To;

   function Open (Target : Logstore_Handles.Endpoint) return Console is
   begin
      return Result : Console do
         Route_To (Target);
      end return;
   end Open;

   function Open (Target : Logstore_Handles.Optional_Endpoint) return Console is
   begin
      return Result : Console do
         Route_To (Target);
      end return;
   end Open;

   function Open_Awaiting return Console is
   begin
      return Result : Console do
         Route_Awaiting;
      end return;
   end Open_Awaiting;

   procedure Attach (Item : in out Console; Target : Logstore_Handles.Endpoint) is
      pragma Unreferenced (Item);
   begin
      Attach (Target);
   end Attach;

   procedure Put (Item : Console; Text : String) is
      pragma Unreferenced (Item);
   begin
      Sink (Text);
   end Put;

   procedure Put_Line (Item : Console; Text : String) is
      pragma Unreferenced (Item);
   begin
      Sink (Text & ASCII.LF);
   end Put_Line;

   procedure Flush (Item : Console) is
      pragma Unreferenced (Item);
   begin
      Flush;
   end Flush;

   procedure Route_Awaiting is
      Activate : Boolean := False;
   begin
      CuBit.Futex_Locks.Lock (Guard);
      if State = Off then
         State := Awaiting;
         Activate := True;
      end if;
      CuBit.Futex_Locks.Unlock (Guard);
      if Activate then
         CuBit.Messages.Set_Console_Sink (Sink'Access);
         --  One channel per program: CuBit.Logging's announcements (and
         --  last words) go through this one, never a second open, which
         --  logstore would take as this publisher replacing the route's.
         CuBit.Logging.Mark_Route (Writer);
         CuBit.Logging.Set_Route
           (Logging_Emit'Access, Logging_Flush'Access, Logging_Minimum'Access);
         CuBit.Process_Calls.Register_Exit_Hook (Flush'Access);
      end if;
   end Route_Awaiting;

   procedure Attach (Target : Logstore_Handles.Endpoint) is
      Binding  : Boolean;
      Opened   : Boolean;
      Q_Head   : Node_Access := null;
      Q_Losses : Unsigned_64 := 0;
   begin
      Inside := True;
      CuBit.Futex_Locks.Lock (Guard);
      Binding := State = Awaiting;
      CuBit.Futex_Locks.Unlock (Guard);
      if Binding then
         CuBit.Futex_Locks.Lock (Writer_Lock);
         CuBit.Futex_Locks.Lock (Guard);
         Binding := State = Awaiting;
         if Binding then
            CuBit.Logging.Retarget (Writer, Target);
         end if;
         CuBit.Futex_Locks.Unlock (Guard);

         if Binding then
            --  Opening the channel is a call to logstore: made outside Guard,
            --  so other threads go on printing (queued, still Awaiting) and
            --  serving meanwhile.
            CuBit.Logging.Open (Writer, Opened);
            if Opened then
               CuBit.Futex_Locks.Lock (Guard);
               Q_Head := Head;
               Head := null;
               Tail := null;
               Queued_Bytes := 0;
               Q_Losses := Queue_Losses;
               Queue_Losses := 0;
               State := Bound;
               CuBit.Futex_Locks.Unlock (Guard);
               Drain_Detached (Q_Head, Q_Losses);
            end if;
         end if;
         CuBit.Futex_Locks.Unlock (Writer_Lock);
      end if;
      Inside := False;
   end Attach;

   function Routed return Boolean is
      Result : Boolean;
   begin
      CuBit.Futex_Locks.Lock (Guard);
      Result := State /= Off;
      CuBit.Futex_Locks.Unlock (Guard);
      return Result;
   end Routed;

   function Awaiting return Boolean is
      Result : Boolean;
   begin
      CuBit.Futex_Locks.Lock (Guard);
      Result := State = Awaiting;
      CuBit.Futex_Locks.Unlock (Guard);
      return Result;
   end Awaiting;

   --  On the introduction's own thread (CuBit.Introductions).
   procedure Attach_Introduced (Value : CuBit.Handles.Endpoint) is
      Ignore : Unsigned_64;
      pragma Unreferenced (Ignore);
   begin
      for Attempt in 1 .. Attach_Attempts loop
         Attach (Logstore_Handles.Granted (Value));
         exit when not Awaiting;
         Ignore := CuBit.Waits.Sleep_For (Attach_Retry_Ms);
      end loop;
   end Attach_Introduced;

   procedure Route_Named (Label : String) is
      Now            : constant CuBit.Handles.Startup.Optional_Endpoint :=
        CuBit.Handles.Startup.Optional_Endpoint_Named (Label);
      Started        : Boolean;
      State_Snapshot : Route_State;
   begin
      CuBit.Futex_Locks.Lock (Guard);
      State_Snapshot := State;
      CuBit.Futex_Locks.Unlock (Guard);
      if State_Snapshot /= Off then
         return;
      elsif Now.Present then
         Route_To (Logstore_Handles.Granted (Now.Value));
      elsif CuBit.Introductions.Awaitable (Label) then
         Route_Awaiting;
         CuBit.Introductions.In_Background (Label, Attach_Introduced'Access, Started);
         if not Started then
            Lose;
         end if;
      end if;
   end Route_Named;

   function Wanted (Level : Logs.Severity) return Boolean is
      State_Snapshot : Route_State;
   begin
      CuBit.Futex_Locks.Lock (Guard);
      State_Snapshot := State;
      CuBit.Futex_Locks.Unlock (Guard);
      return State_Snapshot /= Bound or else CuBit.Logging.Wanted (Writer, Level);
   end Wanted;

   procedure Emit (Value : Logs.Log_Record; Console : Boolean; Accepted : out Boolean) is
      Made           : Logs.Decoded := (Success => True, Value => Value);
      Local_Record   : Logs.Log_Record;
      State_Snapshot : Route_State;
   begin
      Accepted := False;
      if Inside then
         Lose;
         return;
      end if;
      if Console then
         Made := Mark (Value);
      end if;
      if not Made.Success then
         Lose;
         return;
      end if;
      Local_Record := Made.Value;
      Inside := True;
      CuBit.Futex_Locks.Lock (Guard);
      State_Snapshot := State;
      case State_Snapshot is
         when Off =>
            CuBit.Futex_Locks.Unlock (Guard);
            Lose;
         when Awaiting =>
            Enqueue (Local_Record);
            CuBit.Futex_Locks.Unlock (Guard);
            Accepted := True;
         when Bound =>
            CuBit.Futex_Locks.Unlock (Guard);
            CuBit.Futex_Locks.Lock (Writer_Lock);
            CuBit.Logging.Emit (Writer, Local_Record, Accepted);
            CuBit.Futex_Locks.Unlock (Writer_Lock);
      end case;
      Inside := False;
   end Emit;

   procedure Flush is
      Drained        : Boolean;
      State_Snapshot : Route_State;
   begin
      if Inside then
         return;
      end if;
      Inside := True;
      CuBit.Futex_Locks.Lock (Guard);
      State_Snapshot := State;
      CuBit.Futex_Locks.Unlock (Guard);
      if State_Snapshot = Bound then
         CuBit.Futex_Locks.Lock (Writer_Lock);
         CuBit.Logging.Flush (Writer, Drained);
         CuBit.Futex_Locks.Unlock (Writer_Lock);
      end if;
      Inside := False;
   end Flush;

   procedure Logging_Emit (Value : Logs.Log_Record; Accepted : out Boolean) is
   begin
      Emit (Value, Console => False, Accepted => Accepted);
   end Logging_Emit;

   procedure Logging_Flush (Drained : out Boolean) is
      State_Snapshot : Route_State;
   begin
      Drained := False;
      if Inside then
         return;
      end if;
      Inside := True;
      CuBit.Futex_Locks.Lock (Guard);
      State_Snapshot := State;
      CuBit.Futex_Locks.Unlock (Guard);
      if State_Snapshot = Bound then
         CuBit.Futex_Locks.Lock (Writer_Lock);
         CuBit.Logging.Flush (Writer, Drained);
         CuBit.Futex_Locks.Unlock (Writer_Lock);
      end if;
      Inside := False;
   end Logging_Flush;

   function Logging_Minimum return Logs.Severity is
      State_Snapshot : Route_State;
   begin
      CuBit.Futex_Locks.Lock (Guard);
      State_Snapshot := State;
      CuBit.Futex_Locks.Unlock (Guard);
      return (if State_Snapshot = Bound then CuBit.Logging.Minimum (Writer) else Logs.Trace);
   end Logging_Minimum;

   function Lost return Unsigned_64 is
      L : constant Unsigned_64 :=
        CuBit.Atomics.Load_64 (Losses'Address, CuBit.Atomics.Relaxed);
      D : Unsigned_64;
   begin
      CuBit.Futex_Locks.Lock (Writer_Lock);
      D := CuBit.Logging.Dropped (Writer);
      CuBit.Futex_Locks.Unlock (Writer_Lock);
      return (if Unsigned_64'Last - L < D then Unsigned_64'Last else L + D);
   end Lost;

   procedure Program_End is
   begin
      if Routed then
         Flush;
      end if;
   end Program_End;

end CuBit.Console_Route;
