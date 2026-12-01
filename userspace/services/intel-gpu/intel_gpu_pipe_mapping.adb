with Intel_GPU_Diagnostics;
with Intel_GPU_Wait_Report;
with Interfaces; use Interfaces;
with Intel_GPU_Map_Report;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Handles;
with CuBit.Handles.Devices;
with Intel_GPU_Supervisor;
with CuBit.Monotonic;
package body Intel_GPU_Pipe_Mapping is
   package PP renames Intel_GPU_Pipe_Pages;
   Attempted, Mapped : array (PP.Page_Index) of Boolean := [others => False];
   Grant_Deadline_Ms : constant := 30;
   Token_Base : constant Unsigned_64 := 16#4947_0040#;
   Retry_Label : constant Unsigned_32 := 16#F002#;
   Granted_Label : constant Unsigned_32 := 16#F000#;
   function Ready (Item : PP.Page_Index) return Boolean is (Mapped (Item));
   function Prepare
     (Owner : Boolean; Register_Base : Unsigned_64; Item : PP.Page_Index)
      return String
   is
      Msg : Message := NULL_MESSAGE;
      Region : CuBit.Handles.Device_Memory := CuBit.Handles.No_Device_Memory;
   begin
      if Attempted (Item) then return "already-attempted"; end if;
      Attempted (Item) := True;
      if not Owner or else Register_Base = 0 or else
        Register_Base mod PP.Page_Bytes /= 0 or else
        Register_Base > Unsigned_64'Last - PP.Offset (Item) - PP.Page_Bytes
      then return "owner-or-BAR-invalid"; end if;
      Msg.tag := (label => PP.Request_Label, length => 1, protocol => 0, ipc => <>, reserved => 0);
      Msg.words := [Unsigned_64 (Item), 0, 0, 0];
      if not Intel_GPU_Supervisor.Call_Region (Msg, Region, Grant_Deadline_Ms)
        or else Msg.tag /= (label => Granted_Label, length => 0, protocol => 0, ipc => <>, reserved => 0)
        or else Msg.words /= [0, 0, 0, 0]
        or else not CuBit.Handles.Valid (Region)
      then return "grant-denied"; end if;
      if not CuBit.Handles.Devices.Map_Device
           (Region, Register_Base + PP.Offset (Item),
            PP.Address (Item), 1, Read_Only => False)
      then return Intel_GPU_Map_Report.Denied (Register_Base + PP.Offset (Item), 4096); end if;
      Mapped (Item) := True;
      return "ready (NO power reference)";
   end Prepare;
end Intel_GPU_Pipe_Mapping;
