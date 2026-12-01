with Interfaces; use Interfaces;
with CuBit.Handles;
with Intel_Render_Admission;

-- Startup-owned adapter. Single dispatcher owner; no waits or private polling
-- loop. Commands are staged for intel-gpu to pull via its inverted control
-- waker (IPC rev 2: devmgr never calls or submits to intel-gpu); answers are
-- authenticated by the caller on Driver_PID before calling Complete.
-- No capability is delegated: the reservation's session tag is the
-- application's authority (CAP-002).
package Intel_Render_Admission_Native is
   type Broker_Request is limited private;
   function State (Item : Broker_Request) return Intel_Render_Admission.Phase;
   function Session (Item : Broker_Request) return Unsigned_64;
   function Has_Pending_Command (Item : Broker_Request) return Boolean;
   -- Identity is the application's process identity (nonzero).
   procedure Start
     (Item : in out Broker_Request; Identity : Unsigned_64;
      Driver : CuBit.Handles.Endpoint; Driver_PID : Unsigned_64);
   -- At most one mutation: stage one control command for the driver to pull.
   procedure Advance (Item : in out Broker_Request; Token : Unsigned_64);
   -- Take a staged control command to hand to intel-gpu.
   procedure Take_Command
     (Item    : in out Broker_Request;
      Token   : out Unsigned_64;
      Payload : out Intel_Render_Admission.Words;
      Found   : out Boolean);
   -- Deliver an authenticated answer from intel-gpu (Sender = Driver_PID).
   procedure Complete
     (Item     : in out Broker_Request;
      Token    : Unsigned_64;
      From     : Unsigned_64;
      OK       : Boolean;
      Payload  : Intel_Render_Admission.Words;
      Consumed : out Boolean);
   procedure Cancel (Item : in out Broker_Request);
private
   type Broker_Request is limited record
      Transaction   : Intel_Render_Admission.Transaction;
      Driver        : CuBit.Handles.Endpoint;
      Driver_PID    : Unsigned_64 := 0;
      Pending_Send  : Boolean := False;
      Pending_Token : Unsigned_64 := 0;
      Pending_Words : Intel_Render_Admission.Words := [others => 0];
   end record;
end Intel_Render_Admission_Native;
