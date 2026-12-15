------------------------------------------------------------------------------
--  CuBit Zero-Snooping Peer-to-Peer CCL.IPC Stream Introducer (Implementation)
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Futex_Locks;
with CuBit.Handles.IPC;
with CuBit.Launch_Arguments;
with CuBit.Launch_Grants;
with CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Process_IDs;
with CuBit.Protocols;
with CuBit.Threads;
with CuBit.Waits;
with Endpoint_ABI;

package body VST_Introducer is
   package HIPC renames CuBit.Handles.IPC;
   package Prot renames CuBit.Protocols;

   use type CuBit.Launching.Launch_Result;
   use type CuBit.Process_IDs.Process_ID;

   REPLY_OK  : constant Unsigned_32 := 16#F000#;
   REPLY_ERR : constant Unsigned_32 := 16#F001#;

   Max_Pending : constant := 16;

   type Pending_Node is record
      Occupied : Boolean := False;
      PID      : Unsigned_64 := 0;
      Target   : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
   end record;

   Reg_Lock     : CuBit.Futex_Locks.Mutex;
   Broker_Up    : Boolean := False with Atomic;
   Pending      : array (1 .. Max_Pending) of Pending_Node := [others => <>];

   procedure Answer_Simple
     (From  : CuBit.Messages.Process_ID;
      Label : Unsigned_32)
   is
      Msg : constant CuBit.Messages.Message :=
        (tag          => (label => Label, length => 0, protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0,
         words        => [others => 0],
         senderDomain => <>);
      Ignore : Boolean;
   begin
      Ignore := HIPC.Answer_Current (From, Msg);
      pragma Unreferenced (Ignore);
   end Answer_Simple;

   procedure Register_Thread (Argument : Unsigned_64) is
      pragma Unreferenced (Argument);
      Msg    : CuBit.Messages.Message;
      Sender : Unsigned_64;
      From   : CuBit.Messages.Process_ID;
   begin
      HIPC.Accept_Handles (1);
      loop
         Sender := HIPC.Receive_Request (Msg, CuBit.Messages.Wait_Forever);
         if not Endpoint_ABI.Received (Sender) then
            exit when Sender = Endpoint_ABI.Endpoint_Ended;
            goto Next_Iteration;
         end if;
         From := CuBit.Messages.From_Word (Sender);

         if Msg.tag.label = Prot.CCL_IPC_REGISTER_NODE
           and then Msg.words (0) = Prot.CCL_IPC_VERSION
         then
            declare
               Offered : constant HIPC.Received_Handles := HIPC.Take_Offered (From, 1);
               Acc_EP  : constant HIPC.Accepted_Endpoint :=
                 (if Offered.Count = 1 then HIPC.Accept_Endpoint (HIPC.Carried_At (Offered, 1))
                  else (OK => False, Why => <>));
               Stored  : Boolean := False;
               Ignore_C : HIPC.Close_Result;
               pragma Unreferenced (Ignore_C);
            begin
               if Acc_EP.OK then
                  CuBit.Futex_Locks.Lock (Reg_Lock);
                  for I in Pending'Range loop
                     if not Pending (I).Occupied then
                        Pending (I) :=
                          (Occupied => True,
                           PID      => Sender,
                           Target   => Acc_EP.Value);
                        Stored := True;
                        exit;
                     end if;
                  end loop;
                  CuBit.Futex_Locks.Unlock (Reg_Lock);
                  if Stored then
                     Answer_Simple (From, REPLY_OK);
                  else
                     Ignore_C := HIPC.Close (Acc_EP.Value);
                     Answer_Simple (From, REPLY_ERR);
                  end if;
               else
                  Answer_Simple (From, REPLY_ERR);
               end if;
            end;
         else
            Answer_Simple (From, REPLY_ERR);
         end if;

         <<Next_Iteration>>
      end loop;
   end Register_Thread;

   procedure Ensure_Started (OK : out Boolean) is
      Started : Boolean := False;
   begin
      if Broker_Up then
         OK := True;
         return;
      end if;
      CuBit.Threads.Start (Register_Thread'Access, 0, Started);
      if Started then
         Broker_Up := True;
      end if;
      OK := Broker_Up;
   end Ensure_Started;

   procedure Spawn_Node
     (Launcher : CuBit.Launching.Launcher;
      Program  : String;
      Target   : out CuBit.Handles.Endpoint;
      Spawned  : out CuBit.Launching.Child;
      OK       : out Boolean)
   is
      Broker_Ok  : Boolean;
      Args       : constant CuBit.Launch_Arguments.Block (1 .. 0) := [others => 0];
      Grants     : constant CuBit.Launch_Grants.Bytes (1 .. 0) := [others => 0];
      L_Res      : CuBit.Launching.Launch_Result;
      L_Fail     : CuBit.Launch_Arguments.Launch_Failure;
      Target_PID : Unsigned_64;
      Deadline   : Unsigned_64;
      Found      : Boolean := False;
      Ignore_W   : Unsigned_64;
      pragma Unreferenced (L_Fail, Ignore_W);
   begin
      Target := CuBit.Handles.No_Endpoint;
      Spawned := (others => <>);
      OK := False;

      Ensure_Started (Broker_Ok);
      if not Broker_Ok then
         return;
      end if;

      CuBit.Launching.Launch
        (Through   => Launcher,
         Program   => Program,
         Arguments => Args,
         Grants    => Grants,
         Started   => Spawned,
         Result    => L_Res,
         Failure   => L_Fail);

      if L_Res /= CuBit.Launching.Launched
        or else Spawned.Process = CuBit.Process_IDs.No_Process
      then
         return;
      end if;

      Target_PID := CuBit.Process_IDs.To_Word (Spawned.Process);
      Deadline := CuBit.Monotonic.Milliseconds + 5_000;

      loop
         CuBit.Futex_Locks.Lock (Reg_Lock);
         for I in Pending'Range loop
            if Pending (I).Occupied and then Pending (I).PID = Target_PID then
               Target := Pending (I).Target;
               Pending (I) := (others => <>);
               Found := True;
               exit;
            end if;
         end loop;
         CuBit.Futex_Locks.Unlock (Reg_Lock);

         exit when Found or else CuBit.Monotonic.Milliseconds >= Deadline;
         Ignore_W := CuBit.Waits.Sleep_For (2);
      end loop;

      OK := Found and then CuBit.Handles.Valid (Target);
   end Spawn_Node;

   procedure Splice_Endpoints
     (Producer_EP : CuBit.Handles.Endpoint;
      Outlet_Port : Positive;
      Consumer_EP : CuBit.Handles.Endpoint;
      Inlet_Port  : Positive;
      Generation  : Unsigned_64;
      Channel_Key : Unsigned_64 := 0;
      OK          : out Boolean)
   is
      Prep_Msg  : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Prep_Res  : HIPC.Call_Result;
      Conn_Msg  : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Conn_Res  : HIPC.Call_Result;
      Now_Ms    : Unsigned_64;
      Ignore_C  : HIPC.Close_Result;
      pragma Unreferenced (Ignore_C);
   begin
      OK := False;
      if not CuBit.Handles.Valid (Producer_EP)
        or else not CuBit.Handles.Valid (Consumer_EP)
      then
         return;
      end if;

      --  Step 1: Ask Producer to mint a port-scoped, badged Outlet_EP.
      Prep_Msg.tag :=
        (label => Prot.CCL_IPC_PREPARE_OUTLET, length => 2,
         protocol => 0, ipc => <>, reserved => 0);
      Prep_Msg.words (0) := Unsigned_64 (Outlet_Port);
      Prep_Msg.words (1) := Generation;
      Now_Ms := CuBit.Monotonic.Milliseconds;
      Prep_Res := HIPC.Call_With
        (Target   => Producer_EP,
         Msg      => Prep_Msg,
         Deadline => (if Now_Ms <= Unsigned_64'Last - 3_000
                      then Now_Ms + 3_000 else Unsigned_64'Last),
         Handles  => [],
         Capacity => 1);
      if not Prep_Res.Answered
        or else Prep_Msg.tag.label /= REPLY_OK
        or else Prep_Res.Received.Count /= 1
      then
         return;
      end if;

      declare
         Acc_EP : constant HIPC.Accepted_Endpoint :=
           HIPC.Accept_Endpoint (HIPC.Carried_At (Prep_Res.Received, 1));
      begin
         if not Acc_EP.OK then
            return;
         end if;

         --  Step 2: MOVE Outlet_EP directly into Consumer (introducer drops
         --  the ticket and never touches or maps the shared audio ring!).
         Conn_Msg.tag :=
           (label => Prot.CCL_IPC_CONNECT_INLET, length => 3,
            protocol => 0, ipc => <>, reserved => 0);
         Conn_Msg.words (0) := Unsigned_64 (Inlet_Port);
         Conn_Msg.words (1) := Generation;
         Conn_Msg.words (2) := Channel_Key;
         Now_Ms := CuBit.Monotonic.Milliseconds;
         Conn_Res := HIPC.Call_With
           (Target   => Consumer_EP,
            Msg      => Conn_Msg,
            Deadline => (if Now_Ms <= Unsigned_64'Last - 3_000
                         then Now_Ms + 3_000 else Unsigned_64'Last),
            Handles  => [1 => HIPC.Moved (Acc_EP.Value)],
            Capacity => 0);
         if not Conn_Res.Sent_Taken then
            Ignore_C := HIPC.Close (Acc_EP.Value);
         end if;
         OK := Conn_Res.Answered and then Conn_Msg.tag.label = REPLY_OK;
      end;
   end Splice_Endpoints;

   procedure Unsplice_Endpoint
     (Target_EP  : CuBit.Handles.Endpoint;
      Direction  : Unsigned_64;
      Port       : Positive;
      Generation : Unsigned_64 := 0)
   is
      Msg    : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Now_Ms : Unsigned_64;
      Tag    : CuBit.Messages.MessageTag;
   begin
      if not CuBit.Handles.Valid (Target_EP) then
         return;
      end if;
      Msg.tag :=
        (label => Prot.CCL_IPC_UNSPLICE, length => 3,
         protocol => 0, ipc => <>, reserved => 0);
      Msg.words (0) := Direction;
      Msg.words (1) := Unsigned_64 (Port);
      Msg.words (2) := Generation;
      Now_Ms := CuBit.Monotonic.Milliseconds;
      Tag := HIPC.Call
        (Target_EP, Msg,
         (if Now_Ms <= Unsigned_64'Last - 2_000 then Now_Ms + 2_000 else Unsigned_64'Last));
      pragma Unreferenced (Tag);
   end Unsplice_Endpoint;

end VST_Introducer;
