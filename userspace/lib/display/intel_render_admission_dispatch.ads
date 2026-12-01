with Interfaces; use Interfaces;
with CuBit.Handles;
with Intel_Render_Admission;
with Intel_Render_Admission_Native;

-- Single-owner startup dispatcher component.
generic
   Capacity : Positive := 16;
   First_Token : Unsigned_64;
   Last_Token : Unsigned_64;
package Intel_Render_Admission_Dispatch is
   subtype Ticket is Natural range 0 .. Capacity;
   type Dispatcher is limited private;
   procedure Start
     (Object : in out Dispatcher;
      Identity : Unsigned_64;
      Driver : CuBit.Handles.Endpoint;
      Driver_PID : Unsigned_64;
      Now, Deadline : Unsigned_64; ID : out Ticket);
   procedure Step (Object : in out Dispatcher; Now : Unsigned_64);
   function Runnable (Object : Dispatcher) return Boolean;
   function Has_Pending_Command (Object : Dispatcher) return Boolean;
   procedure Take_Command
     (Object  : in out Dispatcher;
      Token   : out Unsigned_64;
      Payload : out Intel_Render_Admission.Words;
      Found   : out Boolean);
   function Next_Deadline (Object : Dispatcher) return Unsigned_64;
   procedure Complete
     (Object   : in out Dispatcher;
      Token    : Unsigned_64;
      From     : Unsigned_64;
      OK       : Boolean;
      Payload  : Intel_Render_Admission.Words;
      Now      : Unsigned_64;
      Consumed : out Boolean);
   procedure Cancel (Object : in out Dispatcher; ID : Ticket);
   function State (Object : Dispatcher; ID : Ticket)
     return Intel_Render_Admission.Phase;
   function Session (Object : Dispatcher; ID : Ticket) return Unsigned_64;
   -- Tickets are never recycled by this component.
   -- Abort is NOT backing retirement. Capacity/token exhaustion fails closed;
   -- reclamation needs a separately confirmed retirement protocol.
private
   type Entry_Record is limited record
      Request : Intel_Render_Admission_Native.Broker_Request;
      Identity, Deadline, Token_Base : Unsigned_64 := 0;
      Deadline_Observed : Boolean := False;
   end record;
   type Entry_Array is array (Positive range <>) of Entry_Record;
   type Dispatcher is limited record
      Entries : Entry_Array (1 .. Capacity);
      Used : Ticket := 0;
      Cursor : Positive range 1 .. Capacity := 1;
      Next_Token : Unsigned_64 := First_Token;
      Last_Time : Unsigned_64 := 0;
      Clock_Failed, Tokens_Exhausted : Boolean := False;
   end record;
end Intel_Render_Admission_Dispatch;
