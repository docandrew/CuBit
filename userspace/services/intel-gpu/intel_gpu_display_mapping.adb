with Intel_GPU_Diagnostics;
with Intel_GPU_Wait_Report;
with Interfaces; use Interfaces;
with Intel_GPU_Map_Report;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Handles;
with CuBit.Handles.Devices;
with Intel_GPU_Supervisor;
with Intel_GPU_Display_Pages;
with CuBit.Monotonic;
package body Intel_GPU_Display_Mapping is
   Attempted, Mapped : Boolean := False;
   function Ready return Boolean is (Mapped);
   function Prepare
     (Owner : Boolean; Register_Base : Unsigned_64) return String
   is
      Msg : Message := NULL_MESSAGE;
      Region : CuBit.Handles.Device_Memory := CuBit.Handles.No_Device_Memory;
   begin
      if Attempted then return "already-attempted"; end if;
      Attempted := True;
      if not Owner or else Register_Base = 0 or else
        Register_Base mod 4096 /= 0 or else
        Register_Base > Unsigned_64'Last - 16#47000#
      then return "owner-or-BAR-invalid"; end if;
      for Index in Intel_GPU_Display_Pages.Page_Index loop
         Msg.tag := (label => Intel_GPU_Display_Pages.Request_Label, length => 1,
                     protocol => 0, ipc => <>, reserved => 0);
         Msg.words := [Unsigned_64 (Index), 0, 0, 0];
         if not Intel_GPU_Supervisor.Call_Region (Msg, Region, 30_000)
           or else Msg.tag /= (label => 16#F000#, length => 0, protocol => 0, ipc => <>, reserved => 0)
           or else Msg.words /= [0, 0, 0, 0]
           or else not CuBit.Handles.Valid (Region)
         then return "grant-denied-or-poll-exhausted"; end if;
         if not CuBit.Handles.Devices.Map_Device
           (Region, Register_Base + Intel_GPU_Display_Pages.Offset (Index),
            Virtual_Base + Unsigned_64 (Index) * 4096, 1, Read_Only => False)
         then return Intel_GPU_Map_Report.Denied
                (Register_Base + Intel_GPU_Display_Pages.Offset (Index), 4096) &
              " (partial mappings retained)"; end if;
      end loop;
      Mapped := True;
      return "ready (NO power writes/reference)";
   end Prepare;
end Intel_GPU_Display_Mapping;
