pragma Ada_2022;
with Ada.Text_IO;
with Interfaces;
with CuBit.Messages;
with CuBit.Process_IDs;
with GPIO_Control_Wire;
with HID_Native_Queues;

procedure HID_Native_Queues_Tests is
   package M renames CuBit.Messages;
   package P renames CuBit.Process_IDs;
   package GW renames GPIO_Control_Wire;
   package Q renames HID_Native_Queues;
   use type Interfaces.Unsigned_32, Interfaces.Unsigned_64;
   use type P.Process_ID, Q.Delivery_Kind, Q.Inbox_Outcome;

   Checks : Natural := 0;
   GPIO_Peer  : constant P.Process_ID := P.From_Word (16#0000_0001_0000_002D#);
   Other_Peer : constant P.Process_ID := P.From_Word (16#0000_0001_0000_0099#);

   procedure Check (Condition : Boolean; Label : String) is
   begin
      Checks := Checks + 1;
      if not Condition then
         raise Program_Error with "FAIL [" & Label & "] check" & Checks'Image;
      end if;
   end Check;

   function Make_GPIO_Event (Lease, Generation : Interfaces.Unsigned_64) return M.Message is
      Msg : M.Message := M.NULL_MESSAGE;
   begin
      Msg.tag.label := Interfaces.Unsigned_32 (GW.OP_GPIO_EVENT);
      Msg.tag.protocol := 1;
      Msg.tag.length := 2;
      Msg.words (0) := Lease;
      Msg.words (1) := Generation;
      return Msg;
   end Make_GPIO_Event;

   Found   : Boolean;
   Outcome : Q.Inbox_Outcome;
   Pub     : P.Process_ID;
   Msg     : M.Message;
   Rep     : Q.Reply_Record;
begin
   --  1. Initially empty.
   Check (not Q.Has_Pending_Reply, "initial empty");
   Q.Poll_Inbox (Pub, Msg, Outcome);
   Check (Outcome = Q.Empty and then Pub = P.No_Process, "initial inbox empty");

   --  2. Kernel process event has priority and leaves endpoint untouched.
   M.Reply_Calls := 0;
   M.Queued_Peer := P.No_Process;
   M.Queued_Message := M.NULL_MESSAGE;
   M.Queued_Message.tag.label := 16#0042#;
   M.Event_Present := True;
   M.Request_Present := True;
   Q.Poll_Inbox (Pub, Msg, Outcome);
   Check (Outcome = Q.Event_Taken and then Pub = P.No_Process and then Msg.tag.label = 16#0042#,
      "kernel event taken first");
   Check (M.Request_Present, "endpoint message left untouched while taking kernel event");
   Check (M.Reply_Calls = 0, "no reply for kernel event");

   --  3. OP_GPIO_EVENT on the endpoint is returned directly as Event_Taken
   --     with zero userspace buffering and no reply.
   M.Queued_Peer := GPIO_Peer;
   M.Queued_Message := Make_GPIO_Event (Lease => 7, Generation => 42);
   M.Request_Present := True;
   Q.Poll_Inbox (Pub, Msg, Outcome);
   Check (Outcome = Q.Event_Taken, "OP_GPIO_EVENT returned directly as Event_Taken");
   Check (Pub = GPIO_Peer, "OP_GPIO_EVENT publisher preserved");
   Check (Msg.tag.label = Interfaces.Unsigned_32 (GW.OP_GPIO_EVENT), "OP_GPIO_EVENT label preserved");
   Check (Msg.words (0) = 7 and then Msg.words (1) = 42, "OP_GPIO_EVENT lease/gen preserved");
   Check (not M.Request_Present, "OP_GPIO_EVENT consumed from kernel endpoint");
   Check (M.Reply_Calls = 0, "no reply sent to one-way OP_GPIO_EVENT");

   --  Nothing buffered in userspace: next poll sees Empty.
   Q.Poll_Inbox (Pub, Msg, Outcome);
   Check (Outcome = Q.Empty and then Pub = P.No_Process, "no userspace event buffering");

   --  4. Unexpected non-OP_GPIO_EVENT service request receives an empty reply
   --     and returns Request_Drained so the pump stays saturated for any
   --     OP_GPIO_EVENT queued behind it.
   M.Queued_Peer := Other_Peer;
   M.Queued_Message := M.NULL_MESSAGE;
   M.Queued_Message.tag.label := 16#1234#;
   M.Request_Present := True;
   M.Reply_Status := 0;
   Q.Poll_Inbox (Pub, Msg, Outcome);
   Check (Outcome = Q.Request_Drained and then Pub = P.No_Process,
      "unexpected request reports Request_Drained");
   Check (M.Reply_Calls = 1 and then M.Reply_Peer = Other_Peer and then Q.Last_Reply_Status = 0,
      "unexpected request answered with empty reply");

   --  Next poll immediately receives OP_GPIO_EVENT without sleeping.
   M.Queued_Peer := GPIO_Peer;
   M.Queued_Message := Make_GPIO_Event (Lease => 7, Generation => 43);
   M.Request_Present := True;
   Q.Poll_Inbox (Pub, Msg, Outcome);
   Check (Outcome = Q.Event_Taken and then Pub = GPIO_Peer and then Msg.words (1) = 43,
      "OP_GPIO_EVENT after unexpected request delivered immediately");
   Check (M.Reply_Calls = 1, "still no reply for OP_GPIO_EVENT");

   --  5. Buffered synchronous GPIO completion sets Has_Pending_Reply and drains cleanly.
   Q.Enqueue_Reply ((Valid => True, Status => Q.Delivered, From => GPIO_Peer,
      Token => 55, Msg => M.NULL_MESSAGE));
   Check (Q.Has_Pending_Reply, "has_pending_reply true when reply queued");
   Q.Poll_Completion (Rep, Found);
   Check (Found and then Rep.Valid and then Rep.Token = 55 and then Rep.Status = Q.Delivered,
      "poll_completion returns queued reply");
   Check (not Q.Has_Pending_Reply, "has_pending_reply false after draining reply");

   Ada.Text_IO.Put_Line ("hid_native_queues_tests: PASS (" & Checks'Image & " checks)");
end HID_Native_Queues_Tests;
