pragma Ada_2022;
with Interfaces;
with CuBit.Messages;
with GPIO_Native_Driver;
with GPIO_Service_Pump;
generic
   with package Driver is new GPIO_Native_Driver (<>);
   Events_Per_Turn, Requests_Per_Turn, Steps_Per_Turn : Positive;
   Setup_Window, Cleanup_Window : Driver.Controller.I.Tick;
package GPIO_Native_Pump is
   type Statistics is record
      Events, Ignored_Events, Requests : Interfaces.Unsigned_64 := 0;
   end record;
   function Observe return Statistics;
   procedure Configure_Parent (Present : Boolean; Accepted : out Boolean);
   function Events_Available return Boolean;
   procedure Note_Parent_IRQ (Noted : out Boolean);
   procedure Take_Parent_Notice (Pending : out Boolean);
   procedure Hold_Requests (Held : Boolean);
   function Requests_Held return Boolean;
   procedure Count_Event;
   procedure Count_Ignored_Event;
   procedure Handle_Request
     (S       : in out Driver.Admin.State;
      Caller  : CuBit.Messages.Process_ID;
      Message : CuBit.Messages.Message);
   procedure Poll_Event (S : in out Driver.Admin.State; Found : out Boolean);
   procedure Poll_Request (S : in out Driver.Admin.State; Found : out Boolean);
   package Pump is new GPIO_Service_Pump
     (Driver.Admin, Events_Per_Turn, Requests_Per_Turn, Steps_Per_Turn, Poll_Event, Poll_Request);
   procedure Step_Turn (S : in out Driver.Admin.State; Result : out Pump.Turn_Report);
   --  CuBit.Foundation.Driver owns kernel event/IRQ/request polling. This
   --  adapter records parent IRQ notices, routes authenticated admin/client
   --  requests with finite setup/cleanup deadlines, and drives bounded steps.
end GPIO_Native_Pump;
