with Interfaces; use Interfaces;

--  Client control admission, before narrowing any untrusted message fields.
--  Strictly separates Audio Playback (DIRECTION_OUTPUT) from Audio Capture /
--  Microphone (DIRECTION_INPUT) by distinct kernel-stamped authority tags.
package Mixer_Control with SPARK_Mode, Pure is
   type Owner_Table is array (Natural range <>) of Unsigned_64;
   type Capture_Table is array (Natural range <>) of Boolean;
   type Words is array (0 .. 3) of Unsigned_64;

   --  Wire word (1) encodings for 48 kHz stereo S16LE output vs input capture.
   Output_Format_Word : constant Unsigned_64 := 2;
   Input_Format_Word  : constant Unsigned_64 := 16#0000_0001_0000_0002#;

   function Master_Allowed
     (Label : Unsigned_32; Length, Flags : Unsigned_8;
      Reserved : Unsigned_16; Data : Words;
      Caller, Control_Authority : Unsigned_64) return Boolean;

   function Allowed
     (Label              : Unsigned_32;
      Length, Flags      : Unsigned_8;
      Reserved           : Unsigned_16;
      Data               : Words;
      Caller             : Unsigned_64;
      Authority_Tag      : Unsigned_64;
      Playback_Authority : Unsigned_64;
      Capture_Authority  : Unsigned_64;
      Owners             : Owner_Table;
      Stream_Is_Capture  : Capture_Table) return Boolean
   with
     Pre  => Owners'First = Stream_Is_Capture'First
             and then Owners'Last = Stream_Is_Capture'Last,
     Post =>
       --  Playback authority can NEVER open a microphone/capture stream.
       (if Label = 16#0500# and then Data (1) = Input_Format_Word
          and then (Capture_Authority = 0
                    or else Capture_Authority = Playback_Authority
                    or else Authority_Tag /= Capture_Authority)
        then not Allowed'Result)
       and then
       --  Capture authority can NEVER open a playback output stream.
       (if Label = 16#0500# and then Data (1) = Output_Format_Word
          and then (Playback_Authority = 0
                    or else Authority_Tag /= Playback_Authority)
        then not Allowed'Result)
       and then
       --  Unbadged callers are always refused.
       (if Authority_Tag = 0 then not Allowed'Result);
end Mixer_Control;
