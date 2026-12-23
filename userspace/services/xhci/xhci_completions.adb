with XHCI_Registers; use XHCI_Registers;

package body XHCI_Completions with SPARK_Mode => On is
   function Next_Position (Position : Queue_Position) return Queue_Position is
     (if Position = Queue_Position'Last then Queue_Position'First
      else Position + 1);

   function Sat_Inc (V : Unsigned_32) return Unsigned_32 is
     (if V < Unsigned_32'Last then V + 1 else Unsigned_32'Last);

   type Target_Kind is (Mailbox_Target, Not_Routed, Bad_Target);

   --  Which mailbox an event belongs to: a Transfer Event to its slot and
   --  endpoint, a Command Completion Event to (0, 0); others are not
   --  completions (the event ring's owner handles them).
   procedure Target
     (Item : Event; Slots : Slot_Number; Kind : out Target_Kind;
      Slot : out Slot_Number; Endpoint : out Endpoint_Number)
   with Post => Slot <= Slots
   is
      Event_Type : constant TRB_Type := Type_Of (Item.Control);
   begin
      Slot := 0;
      Endpoint := 0;
      if Event_Type = TRB_TRANSFER_EVENT then
         if Slot_Of (Item.Control) not in 1 .. Unsigned_32 (Slots) or else
            Endpoint_Of (Item.Control) = 0
         then
            Kind := Bad_Target;
         else
            Kind := Mailbox_Target;
            Slot := Slot_Number (Slot_Of (Item.Control));
            Endpoint := Endpoint_Number (Endpoint_Of (Item.Control));
         end if;
      elsif Event_Type = TRB_COMMAND_COMPLETION then
         Kind := Mailbox_Target;
      else
         Kind := Not_Routed;
      end if;
   end Target;

   function Pending
     (State : Mailboxes; Slot : Slot_Number; Endpoint : Endpoint_Number)
      return Natural is (State.Queues (Slot, Endpoint).Count);

   function Overflow_Count
     (State : Mailboxes; Slot : Slot_Number; Endpoint : Endpoint_Number)
      return Unsigned_32 is (State.Queues (Slot, Endpoint).Overflows);

   function Is_Quarantined
     (State : Mailboxes; Slot : Slot_Number; Endpoint : Endpoint_Number)
      return Boolean is (State.Queues (Slot, Endpoint).Quarantined);

   procedure Clear (State : out Mailboxes) is
   begin
      State.Queues := [others => [others => (others => <>)]];
   end Clear;

   procedure Route
     (State             : in out Mailboxes;
      Item              : Event;
      Result            : out Route_Result;
      Target_Slot       : out Slot_Number;
      Target_Endpoint   : out Endpoint_Number;
      Newly_Quarantined : out Boolean)
   is
      Kind : Target_Kind;
   begin
      Newly_Quarantined := False;
      Target (Item, State.Slots, Kind, Target_Slot, Target_Endpoint);
      case Kind is
         when Not_Routed =>
            Result := Not_A_Completion;
         when Bad_Target =>
            Result := Invalid_Target;
         when Mailbox_Target =>
            declare
               Selected_Slot     : constant Slot_Number := Target_Slot;
               Selected_Endpoint : constant Endpoint_Number := Target_Endpoint;
               Queue : Mailbox renames State.Queues (Selected_Slot, Selected_Endpoint);
            begin
               if Selected_Slot /= 0 and then Queue.Quarantined then
                  Queue.Overflows := Sat_Inc (Queue.Overflows);
                  Queue.Consecutive_Overflows := Sat_Inc (Queue.Consecutive_Overflows);
                  Result := Overrun;
                  return;
               end if;
               if Queue.Count = Queue_Depth then
                  --  Non-blocking ring isolation: evict oldest, keep newest.
                  Queue.Head := Next_Position (Queue.Head);
                  Queue.Items (Queue.Tail) := Item;
                  Queue.Tail := Next_Position (Queue.Tail);
                  Queue.Overflows := Sat_Inc (Queue.Overflows);
                  Queue.Consecutive_Overflows := Sat_Inc (Queue.Consecutive_Overflows);
                  if Selected_Slot /= 0
                    and then Queue.Consecutive_Overflows >= Quarantine_Threshold
                  then
                     Queue.Quarantined := True;
                     Newly_Quarantined := True;
                  end if;
                  Result := Overrun;
                  return;
               end if;
               Queue.Items (Queue.Tail) := Item;
               Queue.Tail := Next_Position (Queue.Tail);
               Queue.Count := Queue.Count + 1;
               Result := Queued;
            end;
      end case;
   end Route;

   procedure Take
     (State : in out Mailboxes; Slot : Slot_Number;
      Endpoint : Endpoint_Number; Item : out Event; Found : out Boolean)
   is
      Queue : Mailbox renames State.Queues (Slot, Endpoint);
   begin
      Found := Queue.Count /= 0;
      Item := (others => 0);
      if Found then
         Item := Queue.Items (Queue.Head);
         Queue.Head := Next_Position (Queue.Head);
         Queue.Count := Queue.Count - 1;
         Queue.Consecutive_Overflows := 0;
      end if;
   end Take;

   procedure Clear_Endpoint
     (State : in out Mailboxes; Slot : Slot_Number; Endpoint : Endpoint_Number)
   is
   begin
      State.Queues (Slot, Endpoint) := (others => <>);
   end Clear_Endpoint;

   procedure Clear_Slot (State : in out Mailboxes; Slot : Slot_Number) is
   begin
      for E in Endpoint_Number loop
         State.Queues (Slot, E) := (others => <>);
         pragma Loop_Invariant
           (for all F in Endpoint_Number'First .. E =>
              State.Queues (Slot, F).Count = 0
              and then not State.Queues (Slot, F).Quarantined);
         pragma Loop_Invariant
           (for all S in 0 .. State.Slots =>
              (if S /= Slot then
                 (for all F in Endpoint_Number =>
                    State.Queues (S, F).Count = State'Loop_Entry.Queues (S, F).Count
                    and then State.Queues (S, F).Overflows = State'Loop_Entry.Queues (S, F).Overflows
                    and then State.Queues (S, F).Quarantined = State'Loop_Entry.Queues (S, F).Quarantined)));
      end loop;
   end Clear_Slot;
end XHCI_Completions;
