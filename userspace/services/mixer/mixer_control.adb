package body Mixer_Control with SPARK_Mode is
   function Master_Allowed
     (Label : Unsigned_32; Length, Flags : Unsigned_8;
      Reserved : Unsigned_16; Data : Words;
      Caller, Control_Authority : Unsigned_64) return Boolean is
   begin
      if Control_Authority = 0 or else Caller /= Control_Authority or else
        Flags /= 0 or else Reserved /= 0 or else Data (2) /= 0 or else Data (3) /= 0
      then return False; end if;
      case Label is
         when 16#0507# =>
            return Length = 0 and then Data (0) = 0 and then Data (1) = 0;
         when 16#0508# =>
            return Length = 2 and then Data (0) <= 100 and then Data (1) <= 1;
         when 16#050A# =>
            --  Set_Output: Output_HDA (1), Output_USB (2), or Output_Bluetooth (3).
            return Length = 1 and then Data (0) in 1 .. 3 and then Data (1) = 0;
         when others => return False;
      end case;
   end Master_Allowed;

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
   is
      Is_Playback : constant Boolean :=
        Playback_Authority /= 0 and then Authority_Tag = Playback_Authority;
      Is_Capture  : constant Boolean :=
        Capture_Authority /= 0
        and then Capture_Authority /= Playback_Authority
        and then Authority_Tag = Capture_Authority;
   begin
      if Caller = 0 or else Caller = Unsigned_64'Last
        or else Authority_Tag = 0
        or else (not Is_Playback and then not Is_Capture)
        or else Flags /= 0 or else Reserved /= 0
        or else Data (2) /= 0 or else Data (3) /= 0
      then
         return False;
      end if;
      if Label = 16#0500# then
         --  Only the format actually implemented by the mixing engine,
         --  strictly gated by direction capability:
         --    Output_Format_Word (DIRECTION_OUTPUT) -> Playback_Authority ONLY
         --    Input_Format_Word  (DIRECTION_INPUT)  -> Capture_Authority ONLY
         if Length /= 2 or else Data (0) /= 48_000 then
            return False;
         end if;
         if Data (1) = Output_Format_Word then
            return Is_Playback;
         elsif Data (1) = Input_Format_Word then
            return Is_Capture;
         else
            return False;
         end if;
      end if;
      if Owners'Length = 0 or else Data (0) > Unsigned_64 (Natural'Last) or else
        Natural (Data (0)) < Owners'First or else Natural (Data (0)) > Owners'Last
      then
         return False;
      end if;
      declare
         Idx : constant Natural := Natural (Data (0));
      begin
         if Idx not in Owners'Range then
            return False;
         end if;
         if Owners (Idx) /= Caller then
            return False;
         end if;
         --  A playback handle may only control playback streams; a capture
         --  handle may only control capture streams.
         if Stream_Is_Capture (Idx) /= Is_Capture then
            return False;
         end if;
      end;
      case Label is
         when 16#0501# | 16#0503# | 16#0509# => -- Close / get volume / playback status
            return Length = 1 and then Data (1) = 0;
         when 16#0502# => -- Volume, 0 .. 2 in unsigned 16.16
            return Length = 2 and then Data (1) <= 16#2_0000#;
         when 16#0504# => -- Pan, 0 .. 1 in unsigned 16.16
            return Length = 2 and then Data (1) <= 16#1_0000#;
         when others =>
            return False;
      end case;
   end Allowed;
end Mixer_Control;
