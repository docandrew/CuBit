with Interfaces; use Interfaces;
with CuBit.Handles;
with CuBit.Capability_Grants;

-- procmgr's side of render admission (CAP-002, PLAN section 9 item 6).
-- For each suspended child the policy approves, procmgr asks devmgr's
-- broker (synchronous Call_Accepting) to admit the child by its process
-- identity; an admitted reply carries the child's render endpoint (devmgr's
-- intel-gpu endpoint badged with the session tag, Read+Write+Grant), which
-- procmgr installs into the child through its CSPACE and then Forgets.
-- Nothing is offered or delegated to devmgr and no slot is reserved.
generic
   with function Broker return CuBit.Handles.Endpoint;
   First_Token, Last_Token : Unsigned_64;
package Intel_Render_Launch_Client is
   Capacity : constant := 16;
   subtype Ticket is Natural range 0 .. Capacity;
   type Phase is (Absent, Rejected, Pending, Admitted, Uncertain);
   type Launcher is limited private;
   -- Trusted startup/policy selection supplies Approved. A manifest request
   -- is not approval. Child must have been captured before policy
   -- evaluation (its incarnation names it to the broker and the driver).
   -- Synchronous up to Deadline (absolute monotonic ms).
   procedure Start
     (Object : in out Launcher; Approved : Boolean;
      Child : CuBit.Capability_Grants.Recipient;
      Deadline : Unsigned_64;
      ID : out Ticket);
   function State (Object : Launcher; ID : Ticket) return Phase;
   -- The render endpoint an Admitted reply carried; No_Endpoint otherwise
   -- and after Forget.
   function Render (Object : Launcher; ID : Ticket) return CuBit.Handles.Endpoint;
   -- Close the render endpoint this launcher holds (after installing a copy
   -- into the child, or on failure). The ticket is not recycled.
   procedure Forget (Object : in out Launcher; ID : Ticket);
private
   type Entry_Record is record
      Current : Phase := Absent;
      Child, Broker, Token, Nonce : Unsigned_64 := 0;
      Endpoint : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
   end record;
   type Entry_Array is array (Positive range 1 .. Capacity) of Entry_Record;
   type Launcher is limited record
      Entries : Entry_Array;
      Used : Ticket := 0;
   end record;
end Intel_Render_Launch_Client;
