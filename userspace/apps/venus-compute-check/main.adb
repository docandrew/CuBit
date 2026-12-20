pragma Ada_2022;
with Interfaces.C;
with CuBit.Console_Route;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Handles.C_ABI;
with Startup;
with Venus_Log_Bridge;
pragma Unreferenced (Venus_Log_Bridge);

procedure main is
   use type Interfaces.C.int;

   function Venus_Compute_Run
     (Render : CuBit.Handles.C_ABI.C_Endpoint) return Interfaces.C.int
   with Import, Convention => C, External_Name => "venus_compute_run";

   RC : Interfaces.C.int;
begin
   CuBit.Console_Route.Route_Named ("logstore");
   CuBit.Messages.Exit_On_Stop;
   if not Startup.Render.Present then
      debugPrint ("venus-compute: FAIL Startup.Render absent" & ASCII.LF);
      return;
   end if;
   RC := Venus_Compute_Run (CuBit.Handles.C_ABI.To_C (Startup.Render.Value));
   if RC /= 0 then
      debugPrint ("venus-compute: FAIL rc=" & Interfaces.C.int'Image (RC) & ASCII.LF);
   end if;
end main;
