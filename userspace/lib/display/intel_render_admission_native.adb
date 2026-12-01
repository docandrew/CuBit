package body Intel_Render_Admission_Native is
   package Core renames Intel_Render_Admission;
   use type Core.Phase;
   function State (Item : Broker_Request) return Core.Phase is
     (Core.State (Item.Transaction));
   function Session (Item : Broker_Request) return Unsigned_64 is
     (Core.Session (Item.Transaction));
   function Has_Pending_Command (Item : Broker_Request) return Boolean is
     (Item.Pending_Send);
   procedure Start
     (Item : in out Broker_Request; Identity : Unsigned_64;
      Driver : CuBit.Handles.Endpoint; Driver_PID : Unsigned_64) is
   begin
      if State (Item) /= Core.Idle then return; end if;
      if Identity = 0 or else Driver_PID = 0 or else not CuBit.Handles.Valid (Driver) then
         Core.Cancel (Item.Transaction);
         return;
      end if;
      Item.Driver := Driver;
      Item.Driver_PID := Driver_PID;
      Item.Pending_Send := False;
      Core.Start (Item.Transaction, Identity);
   end Start;
   procedure Advance (Item : in out Broker_Request; Token : Unsigned_64) is
      Accepted : Boolean;
      Payload : Core.Words;
   begin
      if State (Item) in Core.Reserve_Ready | Core.Activate_Ready |
        Core.Abort_Ready then
         Payload := Core.Request (Item.Transaction);
         Core.Prepare (Item.Transaction, Token, Accepted);
         if not Accepted then return; end if;
         Item.Pending_Send := True;
         Item.Pending_Token := Token;
         Item.Pending_Words := Payload;
         Core.Submitted (Item.Transaction, True);
      end if;
   end Advance;
   procedure Take_Command
     (Item    : in out Broker_Request;
      Token   : out Unsigned_64;
      Payload : out Core.Words;
      Found   : out Boolean) is
   begin
      if Item.Pending_Send then
         Item.Pending_Send := False;
         Token := Item.Pending_Token;
         Payload := Item.Pending_Words;
         Found := True;
      else
         Token := 0;
         Payload := [others => 0];
         Found := False;
      end if;
   end Take_Command;
   procedure Complete
     (Item     : in out Broker_Request;
      Token    : Unsigned_64;
      From     : Unsigned_64;
      OK       : Boolean;
      Payload  : Core.Words;
      Consumed : out Boolean) is
   begin
      Consumed := False;
      Core.Complete (Item.Transaction, Token,
        OK and then From = Item.Driver_PID, Payload, Consumed);
   end Complete;
   procedure Cancel (Item : in out Broker_Request) is
   begin
      Item.Pending_Send := False;
      Core.Cancel (Item.Transaction);
   end Cancel;
end Intel_Render_Admission_Native;
