with Interfaces; use Interfaces;
with Intel_GPU_Map_Report;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Handles;
with CuBit.Handles.Devices;
with Intel_GPU_Supervisor;
package body Intel_GPU_Modeset_Mapping is
   package PP renames Intel_GPU_Modeset_Pages;
   Attempted, Mapped : array (PP.Page) of Boolean := [others => False];
   Grant_Deadline_Ms : constant := 30;
   Granted_Label : constant Unsigned_32 := 16#F000#;
   function Ready (Item : PP.Page) return Boolean is (Mapped (Item));
   function Prepare
     (Owner : Boolean; Register_Base : Unsigned_64; Item : PP.Page)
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
      Msg.words := [PP.Index (Item), 0, 0, 0];
      declare
         Call_OK : constant Boolean :=
           Intel_GPU_Supervisor.Call_Region (Msg, Region, Grant_Deadline_Ms);
      begin
         if not Call_OK
           or else Msg.tag /= (label => Granted_Label, length => 0, protocol => 0, ipc => <>, reserved => 0)
           or else Msg.words /= [0, 0, 0, 0]
           or else not CuBit.Handles.Valid (Region)
         then
            return "grant-denied idx=" & Unsigned_64'Image (PP.Index (Item)) &
              " ok=" & Boolean'Image (Call_OK) &
              " lbl=" & Unsigned_32'Image (Msg.tag.label) &
              " len=" & Unsigned_8'Image (Msg.tag.length) &
              " valid=" & Boolean'Image (CuBit.Handles.Valid (Region));
         end if;
      end;
      if not CuBit.Handles.Devices.Map_Device
           (Region, Register_Base + PP.Offset (Item),
            PP.Address (Item), 1, Read_Only => False)
      then return Intel_GPU_Map_Report.Denied (Register_Base + PP.Offset (Item), 4096); end if;
      Mapped (Item) := True;
      return "ready (NO power reference)";
   end Prepare;
end Intel_GPU_Modeset_Mapping;
