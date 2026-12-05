pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Handles.IPC;
with CuBit.Waits;
with Test_Threads;

package body Departing_Calls is
   package IPC renames CuBit.Handles.IPC;

   OP_HANDLES_HOLD_CALL : constant Unsigned_32 := 16#0931#;
   --  Far beyond the process's life: the call ends with the process.
   CALL_MS   : constant Unsigned_64 := 60_000;
   TAKE_BACK : constant IPC.Handle_Count := 1;

   POLL_MS   : constant Unsigned_64 := 1;

   subtype Caller_Index is Positive range 1 .. Callers;
   type Flag is new Boolean with Atomic;
   Target  : CuBit.Handles.Endpoint;
   Entered : array (Caller_Index) of Flag := [others => False];
   Done    : array (Caller_Index) of aliased Test_Threads.Exit_Word := [others => 0];

   procedure Caller (Argument : Unsigned_64) with Convention => C, No_Return;
   procedure Caller (Argument : Unsigned_64) is
      Msg : Message :=
        (tag => (label => OP_HANDLES_HOLD_CALL, length => 0, protocol => 0,
                 ipc => <>, reserved => 0),
         authorityTag => 0, words => [others => 0], senderDomain => <>);
      Result : IPC.Call_Result;
   begin
      Entered (Caller_Index (Argument)) := True;
      Result := IPC.Call_With (Target, Msg, Deadline_After (CALL_MS), [], TAKE_BACK);
      --  Unreachable in the test: the process ends first.
      pragma Unreferenced (Result);
      Test_Threads.Finish;
   end Caller;

   function Start (Server : CuBit.Handles.Endpoint) return Boolean is
      Ignore : Unsigned_64;
   begin
      Target := Server;
      for K in Done'Range loop
         if not Test_Threads.Start
                  (Caller'Access, Unsigned_64 (K), Test_Threads.New_Stack, Done (K)'Access)
         then
            return False;
         end if;
      end loop;
      --  No settling time: a thread whose call is still queued at the
      --  server holds its pages just the same, and the departing protocol
      --  (the server's barrier) must not wait for these.
      while (for some K in Caller_Index => not Boolean (Entered (K))) loop
         Ignore := CuBit.Waits.Sleep_For (POLL_MS);
      end loop;
      return True;
   end Start;
   OP_HOLD_REPLY : constant Unsigned_32 := 16#090B#;
   Hold_Entered  : Flag := False;
   Hold_Done     : aliased Test_Threads.Exit_Word := 0;

   procedure Hold_Caller (Argument : Unsigned_64) with Convention => C, No_Return;
   procedure Hold_Caller (Argument : Unsigned_64) is
      pragma Unreferenced (Argument);
      Msg : Message :=
        (tag => (label => OP_HOLD_REPLY, length => 0, protocol => 0,
                 ipc => <>, reserved => 0),
         authorityTag => 0, words => [others => 0], senderDomain => <>);
      Ignore : MessageTag;
   begin
      Hold_Entered := True;
      Ignore := capCall (Target, Msg, Deadline_After (CALL_MS));
      pragma Unreferenced (Ignore);
      Test_Threads.Finish;
   end Hold_Caller;

   function Start_Hold (Server : CuBit.Handles.Endpoint) return Boolean is
      Ignore : Unsigned_64;
   begin
      Target := Server;
      Hold_Entered := False;
      if not Test_Threads.Start
               (Hold_Caller'Access, 0, Test_Threads.New_Stack, Hold_Done'Access)
      then
         return False;
      end if;
      while not Boolean (Hold_Entered) loop
         Ignore := CuBit.Waits.Sleep_For (POLL_MS);
      end loop;
      Ignore := CuBit.Waits.Sleep_For (20);
      return True;
   end Start_Hold;
end Departing_Calls;
