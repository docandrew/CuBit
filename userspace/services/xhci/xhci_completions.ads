with Interfaces; use Interfaces;

--  One controller-owned dispatcher, bounded mailboxes per device/endpoint.
--  The native adapter is the sole producer and consumer. This is not a lock-
--  free queue for sharing between CPUs. Do not let class drivers independently
--  dequeue the hardware event ring: each could eat another driver's events.
--  The mailboxes cover the slots the controller enabled (its MaxSlotsEn,
--  sized from HCSPARAMS1 MaxSlots), up to the protocol's 255 slot IDs.
--
--  Non-blocking isolation invariant: no single faulty or un-polled endpoint
--  may ever stall the shared hardware event ring. When a mailbox is full,
--  Route evicts its oldest unread completion, keeps the newest completion,
--  records the overrun on that endpoint alone, and latches quarantine on
--  sustained runaway overruns so the driver can stop the faulty hardware
--  endpoint without affecting the command plane, hotplug, or other devices.
package XHCI_Completions with SPARK_Mode => On is
   PROTOCOL_MAX_SLOTS : constant := 255;
   Queue_Depth : constant := 16;
   --  Consecutive overruns on a device endpoint (without a consumer Take)
   --  before the endpoint is latched as quarantined for hardware stop.
   Quarantine_Threshold : constant Unsigned_32 := 64;

   subtype Slot_Number is Natural range 0 .. PROTOCOL_MAX_SLOTS;
   subtype Endpoint_Number is Natural range 0 .. 31;
   --  (0, 0) is the controller command mailbox, not a USB endpoint.
   type Event is record
      ParameterLo : Unsigned_32 := 0;
      ParameterHi : Unsigned_32 := 0;
      Status : Unsigned_32 := 0;
      Control : Unsigned_32 := 0;
   end record with Convention => C, Size => 128;
   for Event use record
      ParameterLo at 0 range 0 .. 31;
      ParameterHi at 4 range 0 .. 31;
      Status at 8 range 0 .. 31;
      Control at 12 range 0 .. 31;
   end record;

   --  Slots 1 .. Slots (and the command mailbox, slot 0).
   type Mailboxes (Slots : Slot_Number) is private;
   type Route_Result is (Queued, Overrun, Not_A_Completion, Invalid_Target);

   function Pending
     (State : Mailboxes; Slot : Slot_Number; Endpoint : Endpoint_Number)
      return Natural
   with Pre  => Slot <= State.Slots,
        Post => Pending'Result <= Queue_Depth;

   function Overflow_Count
     (State : Mailboxes; Slot : Slot_Number; Endpoint : Endpoint_Number)
      return Unsigned_32
   with Pre => Slot <= State.Slots;

   function Is_Quarantined
     (State : Mailboxes; Slot : Slot_Number; Endpoint : Endpoint_Number)
      return Boolean
   with Pre => Slot <= State.Slots;

   procedure Clear (State : out Mailboxes)
   with Post =>
     (for all S in 0 .. State.Slots =>
        (for all E in Endpoint_Number =>
           Pending (State, S, E) = 0
           and then Overflow_Count (State, S, E) = 0
           and then not Is_Quarantined (State, S, E)));

   --  Non-blocking route: never stalls the hardware event ring.
   --  A Transfer Event for a slot past State.Slots is Invalid_Target.
   --  Command plane (0, 0) is never quarantined; device endpoints latch
   --  quarantine after Quarantine_Threshold consecutive un-drained overruns.
   procedure Route
     (State             : in out Mailboxes;
      Item              : Event;
      Result            : out Route_Result;
      Target_Slot       : out Slot_Number;
      Target_Endpoint   : out Endpoint_Number;
      Newly_Quarantined : out Boolean)
   with Pre  => not Is_Quarantined (State, 0, 0),
        Post => Target_Slot <= State.Slots
          and then not Is_Quarantined (State, 0, 0)
          and then
            (if Newly_Quarantined then
               Result = Overrun
               and then Target_Slot /= 0
               and then Is_Quarantined (State, Target_Slot, Target_Endpoint)
               and then not Is_Quarantined (State'Old, Target_Slot, Target_Endpoint))
          and then
            (for all S in 0 .. State.Slots =>
               (for all E in Endpoint_Number =>
                  (if S /= Target_Slot or else E /= Target_Endpoint then
                     Pending (State, S, E) = Pending (State'Old, S, E)
                     and then Overflow_Count (State, S, E) = Overflow_Count (State'Old, S, E)
                     and then Is_Quarantined (State, S, E) = Is_Quarantined (State'Old, S, E))));

   procedure Take
     (State : in out Mailboxes; Slot : Slot_Number;
      Endpoint : Endpoint_Number; Item : out Event; Found : out Boolean)
   with Pre  => Slot <= State.Slots,
        Post =>
          (if Found then Pending (State, Slot, Endpoint) = Pending (State'Old, Slot, Endpoint) - 1
           else Pending (State, Slot, Endpoint) = 0)
          and then
            (for all S in 0 .. State.Slots =>
               (for all E in Endpoint_Number =>
                  (if S /= Slot or else E /= Endpoint then
                     Pending (State, S, E) = Pending (State'Old, S, E)
                     and then Overflow_Count (State, S, E) = Overflow_Count (State'Old, S, E)
                     and then Is_Quarantined (State, S, E) = Is_Quarantined (State'Old, S, E))));

   --  Clear one endpoint's stale completions and quarantine latch (e.g. when
   --  stopping or re-arming a streaming endpoint).
   procedure Clear_Endpoint
     (State : in out Mailboxes; Slot : Slot_Number; Endpoint : Endpoint_Number)
   with Pre  => Slot <= State.Slots,
        Post => Pending (State, Slot, Endpoint) = 0
          and then not Is_Quarantined (State, Slot, Endpoint)
          and then
            (for all S in 0 .. State.Slots =>
               (for all E in Endpoint_Number =>
                  (if S /= Slot or else E /= Endpoint then
                     Pending (State, S, E) = Pending (State'Old, S, E)
                     and then Overflow_Count (State, S, E) = Overflow_Count (State'Old, S, E)
                     and then Is_Quarantined (State, S, E) = Is_Quarantined (State'Old, S, E))));

   --  A disabled slot's stale completions and quarantine state go with it.
   procedure Clear_Slot (State : in out Mailboxes; Slot : Slot_Number)
   with Pre  => Slot <= State.Slots,
        Post =>
          (for all E in Endpoint_Number =>
             Pending (State, Slot, E) = 0
             and then not Is_Quarantined (State, Slot, E))
          and then
            (for all S in 0 .. State.Slots =>
               (if S /= Slot then
                  (for all E in Endpoint_Number =>
                     Pending (State, S, E) = Pending (State'Old, S, E)
                     and then Overflow_Count (State, S, E) = Overflow_Count (State'Old, S, E)
                     and then Is_Quarantined (State, S, E) = Is_Quarantined (State'Old, S, E))));
private
   subtype Queue_Position is Positive range 1 .. Queue_Depth;
   subtype Queue_Count is Natural range 0 .. Queue_Depth;
   type Event_Array is array (Queue_Position) of Event;
   type Mailbox is record
      Items                 : Event_Array := [others => (others => 0)];
      Head, Tail            : Queue_Position := Queue_Position'First;
      Count                 : Queue_Count := 0;
      Overflows             : Unsigned_32 := 0;
      Consecutive_Overflows : Unsigned_32 := 0;
      Quarantined           : Boolean := False;
   end record;
   type Mailbox_Array is array (Slot_Number range <>, Endpoint_Number range <>) of Mailbox;
   type Mailboxes (Slots : Slot_Number) is record
      Queues : Mailbox_Array (0 .. Slots, Endpoint_Number);
   end record;
end XHCI_Completions;
