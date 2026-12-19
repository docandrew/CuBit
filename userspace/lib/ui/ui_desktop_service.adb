with CuBit.Handles.IPC;
with CuBit.Handles.Startup;
with CuBit.Introductions;

package body UI_Desktop_Service is
   Found : constant CuBit.Handles.Startup.Optional_Endpoint :=
     CuBit.Handles.Startup.Optional_Endpoint_Named (Binding);
   Desktop : CuBit.Handles.Endpoint :=
     (if Found.Present then Found.Value else CuBit.Handles.No_Endpoint);
   Is_Attached : Boolean := False;

   function Endpoint return CuBit.Handles.Endpoint is (Desktop);

   procedure Reconnect (Reconnected : out Boolean) is
      use type CuBit.Introductions.Outcome;
      Got    : constant CuBit.Introductions.Result :=
        CuBit.Introductions.Refresh_Desktop (Timeout_Ms => 1_000);
      Ignore : CuBit.Handles.IPC.Close_Result;
      pragma Unreferenced (Ignore);
   begin
      Reconnected := False;
      if Got.Kind = CuBit.Introductions.Introduced
        and then CuBit.Handles.Valid (Got.Value)
      then
         if CuBit.Handles.Valid (Desktop) then
            Ignore := CuBit.Handles.IPC.Close (Desktop);
         end if;
         Desktop := Got.Value;
         Reconnected := True;
      end if;
   end Reconnect;

   procedure Attach (EP : CuBit.Handles.Endpoint) is
      Ignore : CuBit.Handles.IPC.Close_Result;
      pragma Unreferenced (Ignore);
   begin
      if Is_Attached and then CuBit.Handles.Valid (Desktop) then
         Ignore := CuBit.Handles.IPC.Close (Desktop);
      end if;
      Desktop := EP;
      Is_Attached := CuBit.Handles.Valid (EP);
   end Attach;

   procedure Detach is
      Ignore : CuBit.Handles.IPC.Close_Result;
      pragma Unreferenced (Ignore);
   begin
      if CuBit.Handles.Valid (Desktop) then
         Ignore := CuBit.Handles.IPC.Close (Desktop);
         Desktop := CuBit.Handles.No_Endpoint;
      end if;
      Is_Attached := False;
   end Detach;

   function Dynamically_Attached return Boolean is (Is_Attached);
end UI_Desktop_Service;
