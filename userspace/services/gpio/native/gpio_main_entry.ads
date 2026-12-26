pragma Ada_2022;
with Interfaces;
with CuBit.Control_Events;
with CuBit.Foundation;
with CuBit.Handles.Startup;
with CuBit.Messages;
generic
   Parent_Authority : CuBit.Handles.Startup.Optional_Interrupt;
package GPIO_Main_Entry is
   GPIO_Role : constant CuBit.Foundation.Role_ID := 34;

   procedure Probe_And_Init
     (Present   : out Boolean;
      IRQ       : out CuBit.Handles.Interrupt;
      IRQ_Count : out Positive);

   procedure Send_Readiness (Ready : Boolean);

   procedure On_IRQ
     (Bits : Interfaces.Unsigned_64;
      Done : in out Boolean);

   function Can_Poll_Request return Boolean;

   procedure Handle_Request
     (From    : CuBit.Messages.Process_ID;
      Request : CuBit.Messages.Message;
      Done    : in out Boolean);

   procedure On_Event
     (Item : CuBit.Control_Events.Event;
      Done : in out Boolean);

   procedure Tick
     (Now      : CuBit.Foundation.Milliseconds;
      Did_Work : out Boolean;
      Done     : in out Boolean);

   function Next_Deadline
     (Now : CuBit.Foundation.Milliseconds) return CuBit.Foundation.Milliseconds;

   procedure Quiesce;
end GPIO_Main_Entry;
