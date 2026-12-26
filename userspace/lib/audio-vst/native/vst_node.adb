------------------------------------------------------------------------------
--  CuBit Transparent CCL.IPC Audio Node Runtime (Implementation)
------------------------------------------------------------------------------
pragma Ada_2022;
with System;
with CCL.IPC.Audio_Contract;
with CuBit.Futex_Locks;
with CuBit.Handles.Endpoint_Objects;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Handles.Notifications;
with CuBit.Memory_Loans;
with CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Protocols;
with CuBit.Threads;
with CuBit.Waits;
with Endpoint_ABI;
with Memory_Object_ABI;
with Notification_ABI;

package body VST_Node is
   package EO   renames CuBit.Handles.Endpoint_Objects;
   package HIPC renames CuBit.Handles.IPC;
   package MO   renames CuBit.Handles.Memory_Objects;
   package Notif renames CuBit.Handles.Notifications;
   package Prot renames CuBit.Protocols;

   use type Endpoint_ABI.Outcome;
   use type Memory_Object_ABI.Outcome;
   use type Notification_ABI.Outcome;
   use type HIPC.Reply_Outcome;
   use type System.Address;

   REPLY_OK  : constant Unsigned_32 := 16#F000#;
   REPLY_ERR : constant Unsigned_32 := 16#F001#;

   ---------------------------------------------------------------------------
   --  Shared state protected by lightweight futex mutexes
   ---------------------------------------------------------------------------
   Srv_Instance : CCL.IPC.Server.Instance;
   Op_Handler   : Invoke_Callback := null;
   Stop_Flag    : Boolean := False with Atomic;
   Latest_Gen   : Unsigned_64 := 0 with Atomic;
   Audio_Port   : Natural := 1;
   MIDI_Port    : Natural := 0;

   Data_Wait    : Notif.Waitable := Notif.No_Waitable;
   Stop_Waker   : Notif.Waker    := Notif.No_Waker;

   --  Single active Audio Inlet ring (consumer-owned 4-page CAP_MEMORY).
   Inlet_Lock     : CuBit.Futex_Locks.Mutex;
   Inlet_Active   : Boolean := False;
   Inlet_Mem      : MO.Memory := MO.No_Memory;
   Inlet_Addr     : System.Address := System.Null_Address;
   Inlet_Gen      : Unsigned_64 := 0;
   Inlet_Consumer : VST_Audio_Ring.Block_Rings.Consumer :=
     VST_Audio_Ring.Block_Rings.New_Consumer;

   --  Optional MIDI_Event Inlet ring (consumer-owned 1-page CAP_MEMORY).
   MIDI_Inlet_Lock   : CuBit.Futex_Locks.Mutex;
   MIDI_Inlet_Active : Boolean := False;
   MIDI_Inlet_Mem    : MO.Memory := MO.No_Memory;
   MIDI_Inlet_Addr   : System.Address := System.Null_Address;
   MIDI_Inlet_Gen    : Unsigned_64 := 0;

   --  Up to Max_Fanout simultaneous Outlet consumers (Multiple_Consumers).
   type Outlet_Slot is record
      Active   : Boolean := False;
      Mem      : MO.Memory := MO.No_Memory;
      Addr     : System.Address := System.Null_Address;
      Waker    : Notif.Waker := Notif.No_Waker;
      Gen      : Unsigned_64 := 0;
      Producer : VST_Audio_Ring.Block_Rings.Producer :=
        VST_Audio_Ring.Block_Rings.New_Producer;
   end record;

   Outlet_Lock  : CuBit.Futex_Locks.Mutex;
   Outlet_Slots : array (1 .. Max_Fanout) of Outlet_Slot := [others => <>];

   ---------------------------------------------------------------------------
   --  CCL.IPC.Server dispatch adapter
   ---------------------------------------------------------------------------
   type Dummy_State is null record;
   Empty_State : Dummy_State;

   --  Static control-plane wire envelopes (only touched by single Control_Thread)
   --  so Control_Thread keeps a tiny stack frame well inside the 128 KiB thread stack.
   Ctrl_Req : CCL.IPC.Wire.Request_Envelope;
   Ctrl_Rep : CCL.IPC.Wire.Reply_Envelope;

   procedure Dispatch_Op
     (State   : in out Dummy_State;
      Role    : CCL.IPC.Role_Index;
      Ordinal : CCL.IPC.Op_Ordinal;
      Request : CCL.IPC.Wire.Request_Envelope;
      Reply   : out CCL.IPC.Wire.Reply_Envelope)
   is
      pragma Unreferenced (State, Role);
   begin
      if Op_Handler /= null then
         Op_Handler.all (Ordinal, Request, Reply);
      else
         Reply := CCL.IPC.Wire.Unsupported_Op_Reply;
      end if;
   end Dispatch_Op;

   procedure Handle_CCL_IPC is new CCL.IPC.Server.Handle_Request
     (Service_State => Dummy_State,
      Execute_Op    => Dispatch_Op);

   procedure Answer_Simple
     (From  : CuBit.Messages.Process_ID;
      Label : Unsigned_32;
      W0    : Unsigned_64 := 0)
   is
      Msg : constant CuBit.Messages.Message :=
        (tag          => (label => Label, length => 1, protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0,
         words        => [0 => W0, others => 0],
         senderDomain => <>);
      Ignore : Boolean;
   begin
      Ignore := HIPC.Answer_Current (From, Msg);
      pragma Unreferenced (Ignore);
   end Answer_Simple;

   procedure Retire_Outlet_Slot_Locked (I : Positive) is
      Ignore_MO : Memory_Object_ABI.Outcome;
      Ignore_B  : Boolean;
   begin
      if Outlet_Slots (I).Active then
         if MO.Valid (Outlet_Slots (I).Mem) then
            Ignore_MO := MO.Unmap (Outlet_Slots (I).Mem);
            Ignore_MO := MO.Unadopt (Outlet_Slots (I).Mem);
            Ignore_B := MO.Close (Outlet_Slots (I).Mem);
         end if;
         if Notif.Valid (Outlet_Slots (I).Waker) then
            Ignore_B := Notif.Close (Outlet_Slots (I).Waker);
         end if;
         Outlet_Slots (I) := (others => <>);
      end if;
      pragma Unreferenced (Ignore_MO, Ignore_B);
   end Retire_Outlet_Slot_Locked;

   procedure Retire_Inlet_Locked is
      Ignore_MO : Memory_Object_ABI.Outcome;
      Ignore_B  : Boolean;
   begin
      if Inlet_Active then
         if Inlet_Addr /= System.Null_Address then
            declare
               Ring_View : VST_Audio_Ring.Shared_Ring
                 with Import, Address => Inlet_Addr;
            begin
               VST_Audio_Ring.Mark_Inactive (Ring_View);
            end;
         end if;
         if MO.Valid (Inlet_Mem) then
            Ignore_MO := MO.Unmap (Inlet_Mem);
            Ignore_B := MO.Close (Inlet_Mem);
         end if;
         Inlet_Active := False;
         Inlet_Mem := MO.No_Memory;
         Inlet_Addr := System.Null_Address;
         Inlet_Gen := 0;
         Inlet_Consumer := VST_Audio_Ring.Block_Rings.New_Consumer;
      end if;
      pragma Unreferenced (Ignore_MO, Ignore_B);
   end Retire_Inlet_Locked;

   procedure Retire_MIDI_Inlet_Locked is
      Ignore_MO : Memory_Object_ABI.Outcome;
      Ignore_B  : Boolean;
   begin
      if MIDI_Inlet_Active then
         if MIDI_Inlet_Addr /= System.Null_Address then
            declare
               Ring_View : USB_MIDI_Ring.Ring_Buffer
                 with Import, Address => MIDI_Inlet_Addr;
            begin
               USB_MIDI_Ring.Mark_Inactive (Ring_View);
            end;
         end if;
         if MO.Valid (MIDI_Inlet_Mem) then
            Ignore_MO := MO.Unmap (MIDI_Inlet_Mem);
            Ignore_B := MO.Close (MIDI_Inlet_Mem);
         end if;
         MIDI_Inlet_Active := False;
         MIDI_Inlet_Mem := MO.No_Memory;
         MIDI_Inlet_Addr := System.Null_Address;
         MIDI_Inlet_Gen := 0;
      end if;
      pragma Unreferenced (Ignore_MO, Ignore_B);
   end Retire_MIDI_Inlet_Locked;

   procedure Drain_Carried_Handles
     (From        : CuBit.Messages.Process_ID;
      Max_Handles : Natural)
   is
      Bounded : constant Natural :=
        Natural'Min (Max_Handles, Natural (HIPC.Max_Message_Handles));
   begin
      if Bounded = 0 or else CuBit.Messages."=" (From, CuBit.Messages.No_Process) then
         return;
      end if;
      declare
         Rec    : constant HIPC.Received_Handles :=
           HIPC.Take_Offered (From, HIPC.Handle_Count (Bounded));
         Ignore : HIPC.Close_Result;
         pragma Unreferenced (Ignore);
      begin
         for I in 1 .. Rec.Count loop
            Ignore := HIPC.Close_Word (Rec.Words (I));
         end loop;
      end;
   end Drain_Carried_Handles;

   ---------------------------------------------------------------------------
   --  Background Control Thread: serves DESCRIBE, INVOKE, and peer-to-peer SPLICE
   --  Uses a bounded Receive_Request deadline checking Stop_Flag rather than
   --  CuBit.Foundation.Service / Process_Events (process-global Stop hook and
   --  non-thread-safe Process_Events belong strictly to the main thread).
   ---------------------------------------------------------------------------
   procedure Control_Thread (Argument : Unsigned_64) is
      pragma Unreferenced (Argument);
      Control_Poll_Ms : constant Unsigned_64 := 100;
      Msg             : CuBit.Messages.Message;
      Sender          : Unsigned_64;
      From            : CuBit.Messages.Process_ID;
      Now_Ms          : Unsigned_64;
      Deadline_Ms     : Unsigned_64;
   begin
      HIPC.Accept_Handles (2);

      loop
         exit when Stop_Flag;

         Now_Ms := CuBit.Monotonic.Milliseconds;
         Deadline_Ms := (if Now_Ms <= Unsigned_64'Last - Control_Poll_Ms
                         then Now_Ms + Control_Poll_Ms else Unsigned_64'Last);
         Sender := HIPC.Receive_Request (Msg, Deadline_Ms);
         if not Endpoint_ABI.Received (Sender) then
            exit when Sender = Endpoint_ABI.Endpoint_Ended
              or else Sender = Endpoint_ABI.Right_Moved;
            goto Continue_Loop;
         end if;
         From := CuBit.Messages.From_Word (Sender);
         if not CuBit.Messages.Is_Process (From) then
            if CuBit.Messages.Is_Kernel_Stop
                 (Msg.tag.label, Msg.tag.length, From, Msg.words (0))
            then
               Stop_Flag := True;
               exit;
            end if;
            goto Continue_Loop;
         end if;

         --  1. Standard self-describing CCL.IPC (DESCRIBE / INVOKE)
         if Msg.tag.label = Prot.CCL_IPC_LABEL then
            declare
               Loan_Mem  : MO.Memory := MO.No_Memory;
               Loan_Base : System.Address := System.Null_Address;
               Mapped    : Unsigned_64 := 0;
               Loan_Ok   : Boolean := False;
            begin
               if Msg.words (0) = Prot.CCL_IPC_VERSION then
                  CuBit.Memory_Loans.Map_Offered
                    (From         => From,
                     Min_Bytes    => CCL.IPC.Wire.Loan_Bytes,
                     Writable     => True,
                     Mem          => Loan_Mem,
                     Base         => Loan_Base,
                     Mapped_Bytes => Mapped,
                     OK           => Loan_Ok);
               end if;

               if Loan_Ok and then Mapped >= CCL.IPC.Wire.Loan_Bytes then
                  declare
                     Req_View : CCL.IPC.Wire.Request_Envelope
                       with Import, Address => Loan_Base;
                  begin
                     Ctrl_Req := Req_View;
                  end;

                  Handle_CCL_IPC
                    (S             => Srv_Instance,
                     State         => Empty_State,
                     Caller_Domain => Msg.senderDomain,
                     Caller_Badge  => Msg.authorityTag,
                     Request       => Ctrl_Req,
                     Reply         => Ctrl_Rep);

                  declare
                     Rep_View : CCL.IPC.Wire.Reply_Envelope
                       with Import, Address => Loan_Base;
                  begin
                     Rep_View := Ctrl_Rep;
                  end;

                  CuBit.Memory_Loans.Close_Mapped (Loan_Mem);
                  Answer_Simple (From, REPLY_OK);
               else
                  Answer_Simple (From, REPLY_ERR);
               end if;
            end;

         --  2. Introducer asks us (Producer) for a port-scoped Outlet splice EP
         elsif Msg.tag.label = Prot.CCL_IPC_PREPARE_OUTLET then
            declare
               Gen       : constant Unsigned_64 := Msg.words (1);
               Allowed   : Boolean := False;
               Outlet_EP : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
               M_Out     : Endpoint_ABI.Outcome;
               Rep_Msg   : constant CuBit.Messages.Message :=
                 (tag          => (label => REPLY_OK, length => 1, protocol => 0, ipc => <>, reserved => 0),
                  authorityTag => 0,
                  words        => [0 => Gen, others => 0],
                  senderDomain => <>);
               Given     : HIPC.Reply_Result;
            begin
               CCL.IPC.Server.Validate_Splice_Control
                 (Srv_Instance, Msg.senderDomain, Msg.authorityTag, Allowed);
               if Allowed and then Gen /= 0 then
                  M_Out := EO.Mint_Send
                    (Item   => EO.Own_Receive_Right,
                     Badge  => CCL.IPC.Server.Splice_Badge_For (Gen),
                     Grant  => False,
                     Result => Outlet_EP);
               else
                  M_Out := Endpoint_ABI.Refused_Call;
               end if;
               if M_Out = Endpoint_ABI.Ok and then CuBit.Handles.Valid (Outlet_EP) then
                  Given := HIPC.Reply_With (From, Rep_Msg, [1 => HIPC.Moved (Outlet_EP)]);
                  if Given.Outcome /= HIPC.Transferred then
                     declare
                        Ignore_C : HIPC.Close_Result := HIPC.Close (Outlet_EP);
                        pragma Unreferenced (Ignore_C);
                     begin
                        if Given.Outcome = HIPC.Refused then
                           Answer_Simple (From, REPLY_ERR);
                        end if;
                     end;
                  end if;
               else
                  Answer_Simple (From, REPLY_ERR);
               end if;
            end;

         --  3. Introducer moves Producer's badged Outlet_EP into us (Consumer);
         --     we create our OWN private ring and negotiate directly with Producer!
         elsif Msg.tag.label = Prot.CCL_IPC_CONNECT_INLET then
            declare
               Port       : constant Natural := Natural (Msg.words (0));
               Gen        : constant Unsigned_64 := Msg.words (1);
               Is_MIDI    : constant Boolean := MIDI_Port /= 0 and then Port = MIDI_Port;
               Is_Audio   : constant Boolean := Audio_Port /= 0 and then Port = Audio_Port;
               Pages      : constant Unsigned_64 :=
                 (if Is_MIDI then USB_MIDI_Ring.Ring_Pages else VST_Audio_Ring.Ring_Pages);
               Offered    : constant HIPC.Received_Handles := HIPC.Take_Offered (From, 1);
               Acc_EP     : constant HIPC.Accepted_Endpoint :=
                 (if Offered.Count = 1 then HIPC.Accept_Endpoint (HIPC.Carried_At (Offered, 1))
                  else (OK => False, Why => <>));
               New_Mem    : MO.Memory := MO.No_Memory;
               New_Addr   : System.Address := System.Null_Address;
               Waker_Out  : Notif.Waker := Notif.No_Waker;
               Attach_Msg : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
               Attach_Res : HIPC.Call_Result;
               Ignore_MO  : Memory_Object_ABI.Outcome;
               Ignore_B   : Boolean;
               Ignore_C   : HIPC.Close_Result;
               Now_Ms     : Unsigned_64;
               Allowed    : Boolean := False;
               Succeeded  : Boolean := False;
            begin
               CCL.IPC.Server.Validate_Splice_Control
                 (Srv_Instance, Msg.senderDomain, Msg.authorityTag, Allowed);
               if Allowed and then (Is_Audio or else Is_MIDI)
                 and then Gen /= 0 and then Acc_EP.OK
               then
                  if MO.Create (MO.Own_Process, Pages,
                                Writable => True, Item => New_Mem, Grant => True)
                       = Memory_Object_ABI.Done
                    and then MO.Map (New_Mem, Writable => True, Address => New_Addr)
                       = Memory_Object_ABI.Done
                    and then New_Addr /= System.Null_Address
                  then
                     if Is_MIDI then
                        declare
                           Ring_View : USB_MIDI_Ring.Ring_Buffer
                             with Import, Address => New_Addr;
                        begin
                           USB_MIDI_Ring.Initialize (Ring_View);
                        end;
                     else
                        declare
                           Ring_View : VST_Audio_Ring.Shared_Ring
                             with Import, Address => New_Addr;
                        begin
                           VST_Audio_Ring.Initialize_Header (Ring_View.Header, Gen);
                        end;
                     end if;

                     if Notif.Mint_Waker
                          (Data_Wait, Badge => (if Is_MIDI then 2 else 1),
                           Grant => False, Result => Waker_Out)
                          = Notification_ABI.Ok
                     then
                        Attach_Msg.tag :=
                          (label => Prot.CCL_IPC_ATTACH_RING, length => 1,
                           protocol => 0, ipc => <>, reserved => 0);
                        Attach_Msg.words (0) := Gen;
                        Now_Ms := CuBit.Monotonic.Milliseconds;
                        Attach_Res := HIPC.Call_With
                          (Target   => Acc_EP.Value,
                           Msg      => Attach_Msg,
                           Deadline => (if Now_Ms <= Unsigned_64'Last - 2_000
                                        then Now_Ms + 2_000 else Unsigned_64'Last),
                           Handles  =>
                             [1 => HIPC.Copied (MO.Copy (New_Mem, CuBit.Handles.Read_Write)),
                              2 => HIPC.Moved (Waker_Out)],
                           Capacity => 0);
                        if not Attach_Res.Sent_Taken and then Notif.Valid (Waker_Out) then
                           Ignore_B := Notif.Close (Waker_Out);
                        end if;
                        if Attach_Res.Answered and then Attach_Msg.tag.label = REPLY_OK then
                           Succeeded := True;
                        end if;
                     end if;
                  end if;

                  Ignore_C := HIPC.Close (Acc_EP.Value);
               elsif Acc_EP.OK then
                  Ignore_C := HIPC.Close (Acc_EP.Value);
               elsif Offered.Count = 1 then
                  Ignore_C := HIPC.Close (HIPC.Carried_At (Offered, 1));
               end if;

               if Succeeded then
                  if Is_MIDI then
                     CuBit.Futex_Locks.Lock (MIDI_Inlet_Lock);
                     Retire_MIDI_Inlet_Locked;
                     MIDI_Inlet_Active := True;
                     MIDI_Inlet_Mem := New_Mem;
                     MIDI_Inlet_Addr := New_Addr;
                     MIDI_Inlet_Gen := Gen;
                     CuBit.Futex_Locks.Unlock (MIDI_Inlet_Lock);
                  else
                     CuBit.Futex_Locks.Lock (Inlet_Lock);
                     Retire_Inlet_Locked;
                     Inlet_Active := True;
                     Inlet_Mem := New_Mem;
                     Inlet_Addr := New_Addr;
                     Inlet_Gen := Gen;
                     Inlet_Consumer := VST_Audio_Ring.Block_Rings.New_Consumer;
                     Latest_Gen := Gen;
                     CuBit.Futex_Locks.Unlock (Inlet_Lock);
                  end if;
                  Answer_Simple (From, REPLY_OK, Gen);
               else
                  if MO.Valid (New_Mem) then
                     Ignore_MO := MO.Unmap (New_Mem);
                     Ignore_B := MO.Close (New_Mem);
                  end if;
                  Answer_Simple (From, REPLY_ERR);
               end if;
               pragma Unreferenced (Ignore_MO, Ignore_B, Ignore_C);
            end;

         --  4. Consumer calls our badged Outlet_EP directly with [Ring_Mem, Data_Waker]
         elsif Msg.tag.label = Prot.CCL_IPC_ATTACH_RING then
            declare
               Gen      : constant Unsigned_64 := Msg.words (0);
               Offered  : constant HIPC.Received_Handles := HIPC.Take_Offered (From, 2);
               Acc_Mem  : constant HIPC.Accepted_Memory :=
                 (if Offered.Count = 2 then HIPC.Accept_Memory (HIPC.Carried_At (Offered, 1))
                  else (OK => False, Why => <>));
               Acc_Wake : constant HIPC.Accepted_Waker :=
                 (if Offered.Count = 2 then HIPC.Accept_Waker (HIPC.Carried_At (Offered, 2))
                  else (OK => False, Why => <>));
               Ring_Addr : System.Address := System.Null_Address;
               Attach_Ok : Boolean := False;
               Adopted   : Boolean := False;
               Mapped    : Boolean := False;
               Installed : Boolean := False;
               Ignore_MO : Memory_Object_ABI.Outcome;
               Ignore_B  : Boolean;
            begin
               CCL.IPC.Server.Validate_Splice_Attach
                 (Srv_Instance, Msg.senderDomain, Msg.authorityTag, Gen, Attach_Ok);
               if Attach_Ok and then Acc_Mem.OK and then Acc_Wake.OK then
                  --  Adopt keeps the 2-page ring alive if the consumer dies so
                  --  we never take a zero-page write fault before Wake -> Ended.
                  Adopted := MO.Adopt (Acc_Mem.Value) = Memory_Object_ABI.Done;
                  if Adopted then
                     Mapped := MO.Map (Acc_Mem.Value, Writable => True, Address => Ring_Addr)
                       = Memory_Object_ABI.Done and then Ring_Addr /= System.Null_Address;
                  end if;

                  if Mapped then
                     CuBit.Futex_Locks.Lock (Outlet_Lock);
                     --  Pick first inactive slot (or evict oldest slot if all 4 full).
                     declare
                        Target_Slot : Positive := 1;
                        Found_Free  : Boolean := False;
                     begin
                        for I in Outlet_Slots'Range loop
                           if not Outlet_Slots (I).Active then
                              Target_Slot := I;
                              Found_Free := True;
                              exit;
                           end if;
                        end loop;
                        if not Found_Free then
                           Retire_Outlet_Slot_Locked (1);
                           Target_Slot := 1;
                        end if;
                        Outlet_Slots (Target_Slot) :=
                          (Active   => True,
                           Mem      => Acc_Mem.Value,
                           Addr     => Ring_Addr,
                           Waker    => Acc_Wake.Value,
                           Gen      => Gen,
                           Producer => VST_Audio_Ring.Block_Rings.New_Producer);
                        Latest_Gen := Gen;
                        Installed := True;
                     end;
                     CuBit.Futex_Locks.Unlock (Outlet_Lock);
                  end if;
               end if;

               if Installed then
                  Answer_Simple (From, REPLY_OK, Gen);
               else
                  if Offered.Count = 1 then
                     declare
                        Ignore_C : constant HIPC.Close_Result :=
                          HIPC.Close (HIPC.Carried_At (Offered, 1));
                        pragma Unreferenced (Ignore_C);
                     begin
                        null;
                     end;
                  elsif Offered.Count = 2 then
                     if Acc_Mem.OK then
                        if Mapped then
                           Ignore_MO := MO.Unmap (Acc_Mem.Value);
                        end if;
                        if Adopted then
                           Ignore_MO := MO.Unadopt (Acc_Mem.Value);
                        end if;
                        Ignore_B := MO.Close (Acc_Mem.Value);
                     else
                        declare
                           Ignore_C : constant HIPC.Close_Result :=
                             HIPC.Close (HIPC.Carried_At (Offered, 1));
                           pragma Unreferenced (Ignore_C);
                        begin
                           null;
                        end;
                     end if;
                     if Acc_Wake.OK then
                        Ignore_B := Notif.Close (Acc_Wake.Value);
                     else
                        declare
                           Ignore_C : constant HIPC.Close_Result :=
                             HIPC.Close (HIPC.Carried_At (Offered, 2));
                           pragma Unreferenced (Ignore_C);
                        begin
                           null;
                        end;
                     end if;
                  end if;
                  Answer_Simple (From, REPLY_ERR);
               end if;
               pragma Unreferenced (Ignore_MO, Ignore_B);
            end;

         --  5. Unsplice / retire ring (dir 0 = Inlet, dir 1 = Outlet gen match or 0=all)
         elsif Msg.tag.label = Prot.CCL_IPC_UNSPLICE then
            declare
               Dir     : constant Unsigned_64 := Msg.words (0);
               Port    : constant Natural := Natural (Msg.words (1));
               Gen     : constant Unsigned_64 := Msg.words (2);
               Allowed : Boolean := False;
            begin
               CCL.IPC.Server.Validate_Splice_Control
                 (Srv_Instance, Msg.senderDomain, Msg.authorityTag, Allowed);
               if not Allowed then
                  Answer_Simple (From, REPLY_ERR);
               else
                  if Dir = 0 then
                     if Port = 0 or else (Audio_Port /= 0 and then Port = Audio_Port) then
                        CuBit.Futex_Locks.Lock (Inlet_Lock);
                        if Gen = 0 or else Inlet_Gen = Gen then
                           Retire_Inlet_Locked;
                        end if;
                        CuBit.Futex_Locks.Unlock (Inlet_Lock);
                     end if;
                     if MIDI_Port /= 0 and then (Port = 0 or else Port = MIDI_Port) then
                        CuBit.Futex_Locks.Lock (MIDI_Inlet_Lock);
                        if Gen = 0 or else MIDI_Inlet_Gen = Gen then
                           Retire_MIDI_Inlet_Locked;
                        end if;
                        CuBit.Futex_Locks.Unlock (MIDI_Inlet_Lock);
                     end if;
                  else
                     CuBit.Futex_Locks.Lock (Outlet_Lock);
                     for I in Outlet_Slots'Range loop
                        if Outlet_Slots (I).Active
                          and then (Gen = 0 or else Outlet_Slots (I).Gen = Gen)
                        then
                           Retire_Outlet_Slot_Locked (I);
                        end if;
                     end loop;
                     CuBit.Futex_Locks.Unlock (Outlet_Lock);
                  end if;
                  Answer_Simple (From, REPLY_OK);
               end if;
            end;

         else
            Answer_Simple (From, REPLY_ERR);
         end if;

         Drain_Carried_Handles (From, 2);

         <<Continue_Loop>>
      end loop;
   end Control_Thread;

   ---------------------------------------------------------------------------
   --  Public API
   ---------------------------------------------------------------------------
   procedure Start
     (Server           : CCL.IPC.Server.Instance;
      On_Op            : not null Invoke_Callback;
      Launcher         : CuBit.Handles.Endpoint;
      Started          : out Boolean;
      Audio_Inlet_Port : Natural := 1;
      MIDI_Inlet_Port  : Natural := 0)
   is
      Ctrl_EP  : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
      Reg_Msg  : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Reg_Res  : HIPC.Call_Result;
      Now_Ms   : Unsigned_64;
      Th_Ok    : Boolean := False;
      Ignore_C : HIPC.Close_Result;
      pragma Unreferenced (Ignore_C);
   begin
      Started := False;
      Srv_Instance := Server;
      Op_Handler := On_Op;
      Audio_Port := Audio_Inlet_Port;
      MIDI_Port := MIDI_Inlet_Port;
      Stop_Flag := False;

      if Notif.Create (Notif.Own_Process, Data_Wait) /= Notification_ABI.Ok then
         return;
      end if;

      if Notif.Mint_Waker (Data_Wait, Badge => 1, Grant => False, Result => Stop_Waker)
        /= Notification_ABI.Ok
      then
         declare
            Ignore_W : constant Boolean := Notif.Close (Data_Wait);
            pragma Unreferenced (Ignore_W);
         begin
            Data_Wait := Notif.No_Waitable;
            return;
         end;
      end if;

      --  Start the background control thread BEFORE registering with launcher
      --  so DESCRIBE / INVOKE / SPLICE calls arriving immediately are served.
      CuBit.Threads.Start (Control_Thread'Access, 0, Th_Ok);
      if not Th_Ok then
         return;
      end if;

      if CuBit.Handles.Valid (Launcher) then
         if EO.Mint_Send
              (Item   => EO.Own_Receive_Right,
               Badge  => CCL.IPC.Audio_Contract.PLUGIN_ROLE_BADGE,
               Grant  => True,
               Result => Ctrl_EP) /= Endpoint_ABI.Ok
         then
            return;
         end if;

         Reg_Msg.tag :=
           (label => Prot.CCL_IPC_REGISTER_NODE, length => 1,
            protocol => 0, ipc => <>, reserved => 0);
         Reg_Msg.words (0) := Prot.CCL_IPC_VERSION;
         Now_Ms := CuBit.Monotonic.Milliseconds;
         Reg_Res := HIPC.Call_With
           (Target   => Launcher,
            Msg      => Reg_Msg,
            Deadline => (if Now_Ms <= Unsigned_64'Last - 5_000
                         then Now_Ms + 5_000 else Unsigned_64'Last),
            Handles  => [1 => HIPC.Moved (Ctrl_EP)],
            Capacity => 0);
         if not Reg_Res.Sent_Taken and then CuBit.Handles.Valid (Ctrl_EP) then
            Ignore_C := HIPC.Close (Ctrl_EP);
         end if;
         Started := Reg_Res.Answered and then Reg_Msg.tag.label = REPLY_OK;
      else
         Started := True;
      end if;
   end Start;

   function Shutting_Down return Boolean is (Stop_Flag);

   procedure Stop is
      Ignore : Unsigned_64;
      pragma Unreferenced (Ignore);
   begin
      Stop_Flag := True;
      if Notif.Valid (Stop_Waker) then
         Ignore := Notif.Wake (Stop_Waker);
      end if;
   end Stop;

   procedure Read_Inlet
     (Block      : out VST_Audio_Ring.Audio_Block;
      Taken      : out Boolean;
      Timeout_Us : Unsigned_64 := 5_000)
   is
      Now_Rd   : CuBit.Monotonic.Reading;
      Deadline : Unsigned_64;
      Wake_Res : Unsigned_64;
   begin
      Block := (others => <>);
      Taken := False;

      --  Fast path: try draining an already-queued block with zero syscalls.
      CuBit.Futex_Locks.Lock (Inlet_Lock);
      if Inlet_Active and then Inlet_Addr /= System.Null_Address then
         declare
            Ring_View : VST_Audio_Ring.Shared_Ring
              with Import, Address => Inlet_Addr;
         begin
            VST_Audio_Ring.Try_Take (Inlet_Consumer, Ring_View, Block, Taken);
         end;
      end if;
      CuBit.Futex_Locks.Unlock (Inlet_Lock);
      if Taken or else Stop_Flag then
         return;
      end if;

      --  Otherwise sleep cleanly on Data_Wait until upstream wakes us.
      Now_Rd := CuBit.Monotonic.Read;
      if Now_Rd.Available then
         Deadline := (if Now_Rd.Microseconds <= Unsigned_64'Last - Timeout_Us
                      then Now_Rd.Microseconds + Timeout_Us else Unsigned_64'Last);
      else
         Deadline := CuBit.Monotonic.Milliseconds * 1_000 + Timeout_Us;
      end if;
      Wake_Res := Notif.Wait (Data_Wait, Deadline);
      pragma Unreferenced (Wake_Res);
      if Stop_Flag then
         return;
      end if;

      CuBit.Futex_Locks.Lock (Inlet_Lock);
      if Inlet_Active and then Inlet_Addr /= System.Null_Address then
         declare
            Ring_View : VST_Audio_Ring.Shared_Ring
              with Import, Address => Inlet_Addr;
         begin
            VST_Audio_Ring.Try_Take (Inlet_Consumer, Ring_View, Block, Taken);
         end;
      end if;
      CuBit.Futex_Locks.Unlock (Inlet_Lock);
   end Read_Inlet;

   function Outlet_Needs_Backpressure return Boolean is
      Need : Boolean := False;
   begin
      CuBit.Futex_Locks.Lock (Outlet_Lock);
      for I in Outlet_Slots'Range loop
         if Outlet_Slots (I).Active and then Outlet_Slots (I).Addr /= System.Null_Address then
            declare
               Ring_View : VST_Audio_Ring.Shared_Ring
                 with Import, Address => Outlet_Slots (I).Addr;
               Queued    : Natural := 0;
               Raw_Tgt   : constant Unsigned_64 := Ring_View.Header.Target_Depth;
               Limit     : constant Natural :=
                 (if Raw_Tgt in 1 .. Unsigned_64 (VST_Audio_Ring.Slot_Count - 1)
                  then Natural (Raw_Tgt)
                  else Natural (VST_Audio_Ring.Default_Plugin_Depth));
            begin
               --  If the downstream consumer retired this ring (rewire/disconnect),
               --  immediately drop the dead slot so it can NEVER stall backpressure!
               if not VST_Audio_Ring.Is_Active (Ring_View) then
                  Retire_Outlet_Slot_Locked (I);
               else
                  VST_Audio_Ring.Peek_Queued (Outlet_Slots (I).Producer, Ring_View, Queued);
                  if Queued >= Limit then
                     Need := True;
                     exit;
                  end if;
               end if;
            end;
         end if;
      end loop;
      CuBit.Futex_Locks.Unlock (Outlet_Lock);
      return Need;
   end Outlet_Needs_Backpressure;

   procedure Wait_Outlet_Ready
     (Max_Wait_Us   : Unsigned_64 := 25_000;
      Backpressured : out Boolean)
   is
      Now_Rd   : CuBit.Monotonic.Reading;
      Now_Us   : Unsigned_64;
      Deadline : Unsigned_64;
   begin
      Backpressured := False;
      if not Outlet_Needs_Backpressure then
         return;
      end if;

      Backpressured := True;
      Now_Rd := CuBit.Monotonic.Read;
      Now_Us := (if Now_Rd.Available then Now_Rd.Microseconds
                 else CuBit.Monotonic.Milliseconds * 1_000);
      Deadline := (if Now_Us <= Unsigned_64'Last - Max_Wait_Us
                   then Now_Us + Max_Wait_Us else Unsigned_64'Last);

      while not Stop_Flag and then Outlet_Needs_Backpressure loop
         Now_Rd := CuBit.Monotonic.Read;
         Now_Us := (if Now_Rd.Available then Now_Rd.Microseconds
                    else CuBit.Monotonic.Milliseconds * 1_000);
         exit when Now_Us >= Deadline;
         declare
            Step_End : constant Unsigned_64 :=
              Unsigned_64'Min (Deadline,
                               (if Now_Us <= Unsigned_64'Last - 500
                                then Now_Us + 500 else Unsigned_64'Last));
         begin
            CuBit.Waits.Sleep_Until (CuBit.Waits.Microseconds (Step_End));
         end;
      end loop;
   end Wait_Outlet_Ready;

   procedure Write_Outlet
     (Block : VST_Audio_Ring.Audio_Block)
   is
      Backpressured : Boolean;
      Pushed        : Boolean;
      Wake_Res      : Unsigned_64;
   begin
      Wait_Outlet_Ready (Max_Wait_Us => 25_000, Backpressured => Backpressured);
      CuBit.Futex_Locks.Lock (Outlet_Lock);
      for I in Outlet_Slots'Range loop
         if Outlet_Slots (I).Active and then Outlet_Slots (I).Addr /= System.Null_Address then
            declare
               Ring_View : VST_Audio_Ring.Shared_Ring
                 with Import, Address => Outlet_Slots (I).Addr;
               Retired   : Boolean := False;
            begin
               if not VST_Audio_Ring.Is_Active (Ring_View) then
                  Retire_Outlet_Slot_Locked (I);
                  Retired := True;
               else
                  VST_Audio_Ring.Try_Push (Outlet_Slots (I).Producer, Ring_View, Block, Pushed);
               end if;
               if not Retired and then Notif.Valid (Outlet_Slots (I).Waker) then
                  Wake_Res := Notif.Wake (Outlet_Slots (I).Waker);
                  --  If the downstream consumer died, kernel immediately returns
                  --  Ended or Revoked: retire, unadopt & free its ring transparently!
                  if Wake_Res = Notification_ABI.Ended
                    or else Wake_Res = Notification_ABI.Revoked
                  then
                     Retire_Outlet_Slot_Locked (I);
                  end if;
               end if;
            end;
         end if;
      end loop;
      CuBit.Futex_Locks.Unlock (Outlet_Lock);
   end Write_Outlet;

   procedure Read_MIDI_Event
     (Event : out USB_MIDI_Ring.MIDI_Event;
      Taken : out Boolean)
   is
   begin
      Event := (others => <>);
      Taken := False;
      CuBit.Futex_Locks.Lock (MIDI_Inlet_Lock);
      if MIDI_Inlet_Active and then MIDI_Inlet_Addr /= System.Null_Address then
         declare
            Ring_View : USB_MIDI_Ring.Ring_Buffer
              with Import, Address => MIDI_Inlet_Addr;
         begin
            USB_MIDI_Ring.Pop (Ring_View, Event, Taken);
         end;
      end if;
      CuBit.Futex_Locks.Unlock (MIDI_Inlet_Lock);
   end Read_MIDI_Event;

   function Inlet_Connected return Boolean is
      Res : Boolean;
   begin
      CuBit.Futex_Locks.Lock (Inlet_Lock);
      Res := Inlet_Active;
      CuBit.Futex_Locks.Unlock (Inlet_Lock);
      return Res;
   end Inlet_Connected;

   function MIDI_Inlet_Connected return Boolean is
      Res : Boolean;
   begin
      CuBit.Futex_Locks.Lock (MIDI_Inlet_Lock);
      Res := MIDI_Inlet_Active;
      CuBit.Futex_Locks.Unlock (MIDI_Inlet_Lock);
      return Res;
   end MIDI_Inlet_Connected;

   function Inlet_Generation return Unsigned_64 is
      Res : Unsigned_64;
   begin
      CuBit.Futex_Locks.Lock (Inlet_Lock);
      Res := Inlet_Gen;
      CuBit.Futex_Locks.Unlock (Inlet_Lock);
      return Res;
   end Inlet_Generation;

   function Outlet_Consumer_Count return Natural is
      N : Natural := 0;
   begin
      CuBit.Futex_Locks.Lock (Outlet_Lock);
      for I in Outlet_Slots'Range loop
         if Outlet_Slots (I).Active then
            N := N + 1;
         end if;
      end loop;
      CuBit.Futex_Locks.Unlock (Outlet_Lock);
      return N;
   end Outlet_Consumer_Count;

   function Active_Generation return Unsigned_64 is (Latest_Gen);

end VST_Node;
