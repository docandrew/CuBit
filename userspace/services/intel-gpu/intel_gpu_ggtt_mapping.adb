with Intel_GPU_Diagnostics;
with Intel_GPU_Wait_Report;
with Interfaces; use Interfaces;
with Intel_GPU_Map_Report;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Handles;
with CuBit.Handles.Devices;
with Intel_GPU_Supervisor;
with Intel_GPU_GGTT_Access;
with CuBit.Monotonic;
package body Intel_GPU_GGTT_Mapping is
   Attempted, Mapped : Boolean := False;
   Mapped_Bytes : Unsigned_64 := 0;
   function Ready return Boolean is (Mapped);
   function Bytes return Unsigned_64 is (Mapped_Bytes);

   function Prepare
     (Owner, Reset_Complete : Boolean;
      Register_Base, Table_Bytes : Unsigned_64) return String
   is
      Chunk_Bytes : constant Unsigned_64 := 2 * 1024 * 1024;
      Physical : Unsigned_64;
      Msg : Message := NULL_MESSAGE;
      Region : CuBit.Handles.Device_Memory := CuBit.Handles.No_Device_Memory;
   begin
      if Attempted then return "already-attempted"; end if;
      Attempted := True;
      if not Owner or else not Reset_Complete or else Register_Base = 0 or else
        Register_Base mod 4096 /= 0 or else
        Register_Base > Unsigned_64'Last - 16#100_0000# or else
        Table_Bytes not in 2_097_152 | 4_194_304 | 8_388_608
      then return "owner-reset-or-extent-invalid"; end if;
      Physical := Register_Base + 16#80_0000#;
      Msg.tag := (label => Intel_GPU_GGTT_Access.Write_Request_Label, length => 0,
                  protocol => 0, ipc => <>, reserved => 0);
      if not Intel_GPU_Supervisor.Call_Region (Msg, Region, 30_000)
        or else Msg.tag /= (label => 16#F000#, length => 2, protocol => 0, ipc => <>, reserved => 0)
        or else Msg.words /= [Physical, Table_Bytes, 0, 0]
        or else not CuBit.Handles.Valid (Region)
      then return "grant-denied-or-poll-exhausted"; end if;
      -- UC/NX MAP_DEVICE aliases, distinct from the read-only inspection view.
      -- Every supported size is a multiple of 2MiB. Keep calls below the
      -- kernel's 1024-page limit and retain partial maps if a later call fails.
      for Chunk in Unsigned_64 range 0 .. Table_Bytes / Chunk_Bytes - 1 loop
         if not CuBit.Handles.Devices.Map_Device
           (Region, Physical + Chunk * Chunk_Bytes,
            Virtual_Base + Chunk * Chunk_Bytes, 512, Read_Only => False)
         then return Intel_GPU_Map_Report.Denied (Physical + Chunk * Chunk_Bytes, Chunk_Bytes) &
              " (partial mappings retained)"; end if;
      end loop;
      Mapped_Bytes := Table_Bytes;
      Mapped := True;
      return "ready (NO PTE writes)";
   end Prepare;
end Intel_GPU_GGTT_Mapping;
