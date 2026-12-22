with Interfaces;
with CuBit.Clocks;
with CuBit.Audio_Control;
package Desktop_Status_Refresh is
   procedure Request_Clock (Sequence : in out Interfaces.Unsigned_64);
   procedure Request_Audio (Sequence : in out Interfaces.Unsigned_64);
   procedure Set_Audio (Level : CuBit.Audio_Control.Percent; Muted : Boolean;
                        Sequence : in out Interfaces.Unsigned_64);
   procedure Set_Audio_Output (Target : CuBit.Audio_Control.Output_Device;
                               Sequence : in out Interfaces.Unsigned_64);
   procedure Set_Replacement (On : Boolean; Sequence : in out Interfaces.Unsigned_64);
   function Replacement_Shown return Boolean;
   procedure Take_Replacement (Confirmed : out Boolean; Changed : out Boolean;
                               Answered : out Boolean);
   procedure Take_Clock (Value : out CuBit.Clocks.Snapshot; Fresh : out Boolean);
   procedure Take_Audio (Value : out CuBit.Audio_Control.State; Fresh : out Boolean);
end Desktop_Status_Refresh;
