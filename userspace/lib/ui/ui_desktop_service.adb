with CuBit.Handles.IPC;
with CuBit.Handles.Startup;
with CuBit.Introductions;

package body UI_Desktop_Service is
   Found : constant CuBit.Handles.Startup.Optional_Endpoint :=
     CuBit.Handles.Startup.Optional_Endpoint_Named (Binding);
   Desktop : CuBit.Handles.Endpoint :=
     (if Found.Present then Found.Value else CuBit.Handles.No_Endpoint);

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
end UI_Desktop_Service;
