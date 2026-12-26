pragma Ada_2022;
with GPIO_Admin_Wire;
with GPIO_Native_Clock;
with GPIO_IRQ_Notices;
package body GPIO_Native_Pump is
   package M renames CuBit.Messages;
   package I renames Driver.Controller.I;
   package A renames GPIO_Admin_Wire;
   use type Interfaces.Unsigned_64, I.Tick;
   Counts  : Statistics;
   Notices : GPIO_IRQ_Notices.State;

   procedure Configure_Parent (Present : Boolean; Accepted : out Boolean) is
   begin
      GPIO_IRQ_Notices.Configure (Notices, Present, Accepted);
   end Configure_Parent;

   function Events_Available return Boolean is
     (GPIO_IRQ_Notices.Parent_Present (Notices));

   procedure Note_Parent_IRQ (Noted : out Boolean) is
   begin
      GPIO_IRQ_Notices.Note (Notices, M.No_Process, True, True, Noted);
   end Note_Parent_IRQ;

   procedure Take_Parent_Notice (Pending : out Boolean) is
   begin
      GPIO_IRQ_Notices.Take (Notices, Pending);
   end Take_Parent_Notice;

   procedure Hold_Requests (Held : Boolean) is
   begin
      GPIO_IRQ_Notices.Hold (Notices, Held);
   end Hold_Requests;

   function Requests_Held return Boolean is
     (GPIO_IRQ_Notices.Requests_Held (Notices));

   function Observe return Statistics is (Counts);

   procedure Increment (Value : in out Interfaces.Unsigned_64) is
   begin
      if Value < Interfaces.Unsigned_64'Last then
         Value := Value + 1;
      end if;
   end Increment;

   procedure Count_Event is
   begin
      Increment (Counts.Events);
   end Count_Event;

   procedure Count_Ignored_Event is
   begin
      Increment (Counts.Ignored_Events);
   end Count_Ignored_Event;

   function Deadline (Now, Window : I.Tick) return I.Tick is
      Last_Finite : constant I.Tick := I.Tick'Last - 1;
   begin
      if Window > Last_Finite or else Now >= Last_Finite or else Window > Last_Finite - Now
      then
         return Last_Finite;
      end if;
      return Now + Window;
   end Deadline;

   procedure Limits (Setup, Cleanup : out I.Tick) is
      Now       : I.Tick;
      Available : Boolean;
   begin
      GPIO_Native_Clock.Read (Now, Available);
      Setup   := 0;
      Cleanup := 0;
      if Available then
         Setup   := Deadline (Now, Setup_Window);
         Cleanup := Deadline (Now, Cleanup_Window);
      end if;
   end Limits;

   procedure Handle_Request
     (S       : in out Driver.Admin.State;
      Caller  : M.Process_ID;
      Message : M.Message)
   is
      Result         : Driver.Client.Report;
      Setup, Cleanup : I.Tick;
   begin
      Increment (Counts.Requests);
      if Message.tag.label in A.OP_GPIO_ADMIT_SINK | A.OP_GPIO_RETIRE_SINK then
         Limits (Setup, Cleanup);
         Driver.Native_Admin.Handle (S, Caller, Message, Setup, Cleanup);
      else
         Driver.Native_Client.Handle
           (Caller, Message, Result, Events_Available => Events_Available);
      end if;
   end Handle_Request;

   procedure Poll_Event (S : in out Driver.Admin.State; Found : out Boolean) is
      pragma Unreferenced (S);
   begin
      Found := False;
   end Poll_Event;

   procedure Poll_Request (S : in out Driver.Admin.State; Found : out Boolean) is
      pragma Unreferenced (S);
   begin
      Found := False;
   end Poll_Request;

   procedure Step_Turn (S : in out Driver.Admin.State; Result : out Pump.Turn_Report) is
   begin
      Pump.Turn (S, Result);
   end Step_Turn;
end GPIO_Native_Pump;
