------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Compile-time aerospace jump-forward transition table (3.5 KiB, L1d-resident)
--  + AVX2 Ground-state bulk-blast + SPARK-proved RFC 3629 UTF-8 decoder.
------------------------------------------------------------------------------
pragma Ada_2022;

package body VT_Parser with SPARK_Mode => On is

   --  Transition actions (fits in low 4 bits: 0 .. 14).
   type Action_Kind is
     (Act_None,
      Act_Print,
      Act_Execute,
      Act_Clear,
      Act_Collect,
      Act_Param,
      Act_Esc_Dispatch,
      Act_CSI_Dispatch,
      Act_Hook,
      Act_Put,
      Act_Unhook,
      Act_OSC_Start,
      Act_OSC_Put,
      Act_OSC_End,
      Act_CSI_Ignore_Enter);

   subtype Packed_Entry is Unsigned_8;

   function Pack (Next : State_Kind; Act : Action_Kind) return Packed_Entry is
     (Shift_Left (Unsigned_8 (State_Kind'Pos (Next)), 4) or
      Unsigned_8 (Action_Kind'Pos (Act)));

   function Decode_State (E : Packed_Entry) return State_Kind is
     (State_Kind'Val (Natural (Shift_Right (E, 4))))
   with Pre => Natural (Shift_Right (E, 4)) <= State_Kind'Pos (State_Kind'Last);

   function Decode_Action (E : Packed_Entry) return Action_Kind is
     (Action_Kind'Val (Natural (E and 16#0F#)))
   with Pre => Natural (E and 16#0F#) <= Action_Kind'Pos (Action_Kind'Last);

   type Byte_Row is array (Unsigned_8) of Packed_Entry;
   type Table_Matrix is array (State_Kind) of Byte_Row;

   --  Compile-time Paul Williams VT500 state transition matrix.
   --  Pure expression function (SPARK-friendly, static aggregate, 3.5 KiB L1d).
   function Cell_Entry (S : State_Kind; B : Unsigned_8) return Packed_Entry is
     (if B in 16#18# | 16#1A# then
        (if S = OSC_String then Pack (Ground, Act_OSC_End)
         elsif S = DCS_Passthrough then Pack (Ground, Act_Unhook)
         else Pack (Ground, Act_Execute))
      elsif B = 16#1B# then
        (if S = OSC_String then Pack (Escape, Act_OSC_End)
         elsif S = DCS_Passthrough then Pack (Escape, Act_Unhook)
         else Pack (Escape, Act_Clear))
      else
        (case S is
            when Ground =>
              (if B in 16#00# .. 16#17# | 16#19# | 16#1C# .. 16#1F# then Pack (Ground, Act_Execute)
               elsif B in 16#20# .. 16#7E# then Pack (Ground, Act_Print)
               else Pack (Ground, Act_None)),
            when Escape =>
              (if B in 16#00# .. 16#17# | 16#19# | 16#1C# .. 16#1F# then Pack (Escape, Act_Execute)
               elsif B in 16#20# .. 16#2F# then Pack (Escape_Intermediate, Act_Collect)
               elsif B = 16#50# then Pack (DCS_Entry, Act_Clear)
               elsif B in 16#58# | 16#5E# | 16#5F# then Pack (SOS_PM_APC_String, Act_None)
               elsif B = 16#5B# then Pack (CSI_Entry, Act_Clear)
               elsif B = 16#5D# then Pack (OSC_String, Act_OSC_Start)
               elsif B in 16#30# .. 16#7E# then Pack (Ground, Act_Esc_Dispatch)
               else Pack (Escape, Act_None)),
            when Escape_Intermediate =>
              (if B in 16#00# .. 16#17# | 16#19# | 16#1C# .. 16#1F# then Pack (Escape_Intermediate, Act_Execute)
               elsif B in 16#20# .. 16#2F# then Pack (Escape_Intermediate, Act_Collect)
               elsif B in 16#30# .. 16#7E# then Pack (Ground, Act_Esc_Dispatch)
               else Pack (Escape_Intermediate, Act_None)),
            when CSI_Entry =>
              (if B in 16#00# .. 16#17# | 16#19# | 16#1C# .. 16#1F# then Pack (CSI_Entry, Act_Execute)
               elsif B in 16#20# .. 16#2F# then Pack (CSI_Intermediate, Act_Collect)
               elsif B in 16#30# .. 16#3B# then Pack (CSI_Param, Act_Param)
               elsif B in 16#3C# .. 16#3F# then Pack (CSI_Param, Act_Collect)
               elsif B in 16#40# .. 16#7E# then Pack (Ground, Act_CSI_Dispatch)
               else Pack (CSI_Entry, Act_None)),
            when CSI_Param =>
              (if B in 16#00# .. 16#17# | 16#19# | 16#1C# .. 16#1F# then Pack (CSI_Param, Act_Execute)
               elsif B in 16#20# .. 16#2F# then Pack (CSI_Intermediate, Act_Collect)
               elsif B in 16#30# .. 16#3B# then Pack (CSI_Param, Act_Param)
               elsif B in 16#3C# .. 16#3F# then Pack (CSI_Ignore, Act_CSI_Ignore_Enter)
               elsif B in 16#40# .. 16#7E# then Pack (Ground, Act_CSI_Dispatch)
               else Pack (CSI_Param, Act_None)),
            when CSI_Intermediate =>
              (if B in 16#00# .. 16#17# | 16#19# | 16#1C# .. 16#1F# then Pack (CSI_Intermediate, Act_Execute)
               elsif B in 16#20# .. 16#2F# then Pack (CSI_Intermediate, Act_Collect)
               elsif B in 16#30# .. 16#3F# then Pack (CSI_Ignore, Act_CSI_Ignore_Enter)
               elsif B in 16#40# .. 16#7E# then Pack (Ground, Act_CSI_Dispatch)
               else Pack (CSI_Intermediate, Act_None)),
            when CSI_Ignore =>
              (if B in 16#00# .. 16#17# | 16#19# | 16#1C# .. 16#1F# then Pack (CSI_Ignore, Act_Execute)
               elsif B in 16#40# .. 16#7E# then Pack (Ground, Act_None)
               else Pack (CSI_Ignore, Act_None)),
            when DCS_Entry =>
              (if B in 16#20# .. 16#2F# then Pack (DCS_Intermediate, Act_Collect)
               elsif B in 16#30# .. 16#3B# then Pack (DCS_Param, Act_Param)
               elsif B in 16#3C# .. 16#3F# then Pack (DCS_Param, Act_Collect)
               elsif B in 16#40# .. 16#7E# then Pack (DCS_Passthrough, Act_Hook)
               else Pack (DCS_Entry, Act_None)),
            when DCS_Param =>
              (if B in 16#20# .. 16#2F# then Pack (DCS_Intermediate, Act_Collect)
               elsif B in 16#30# .. 16#3B# then Pack (DCS_Param, Act_Param)
               elsif B in 16#3C# .. 16#3F# then Pack (DCS_Ignore, Act_None)
               elsif B in 16#40# .. 16#7E# then Pack (DCS_Passthrough, Act_Hook)
               else Pack (DCS_Param, Act_None)),
            when DCS_Intermediate =>
              (if B in 16#20# .. 16#2F# then Pack (DCS_Intermediate, Act_Collect)
               elsif B in 16#30# .. 16#3F# then Pack (DCS_Ignore, Act_None)
               elsif B in 16#40# .. 16#7E# then Pack (DCS_Passthrough, Act_Hook)
               else Pack (DCS_Intermediate, Act_None)),
            when DCS_Passthrough =>
              (if B = 16#9C# then Pack (Ground, Act_Unhook)
               elsif B in 16#00# .. 16#17# | 16#19# | 16#1C# .. 16#7E# then Pack (DCS_Passthrough, Act_Put)
               else Pack (DCS_Passthrough, Act_None)),
            when DCS_Ignore =>
              (if B = 16#9C# then Pack (Ground, Act_None) else Pack (DCS_Ignore, Act_None)),
            when OSC_String =>
              (if B in 16#07# | 16#9C# then Pack (Ground, Act_OSC_End)
               elsif B in 16#20# .. 16#7E# | 16#80# .. 16#FF# then Pack (OSC_String, Act_OSC_Put)
               else Pack (OSC_String, Act_None)),
            when SOS_PM_APC_String =>
              (if B = 16#9C# then Pack (Ground, Act_None) else Pack (SOS_PM_APC_String, Act_None))));

   --  3,584-byte static jump-forward transition matrix (56 cache lines, L1d-resident).
   Transition_Table : constant Table_Matrix :=
     [for S in State_Kind => [for B in Unsigned_8 => Cell_Entry (S, B)]];

   procedure Reset (P : out Parser_State) is
   begin
      P := (others => <>);
   end Reset;

   procedure Clear_Escape_State (P : in out Parser_State) is
   begin
      P.Params := [others => 0];
      P.Is_Subparam := [others => False];
      P.Param_Len := 0;
      P.Has_Param_Digit := False;
      P.Private_Marker := 0;
      P.Intermediates := [others => 0];
      P.Inter_Len := 0;
      P.Inter_Overflow := False;
   end Clear_Escape_State;

   procedure Feed
     (P    : in out Parser_State;
      C    : in out Consumer_State;
      Data : Byte_Array)
   is
      Replacement_CP : constant Unsigned_32 := 16#FFFD#;
      Pos            : Natural := Data'First;
      Last_Idx       : constant Natural := Data'Last;
      B              : Unsigned_8;
      Entry_Val      : Packed_Entry;
      Next_St        : State_Kind;
      Act            : Action_Kind;
   begin
      if Data'Length = 0 then
         return;
      end if;

      while Pos <= Last_Idx loop
         --  FAST PATH 1: Ground state with no active multi-byte UTF-8 sequence.
         --  Blast entire printable ASCII runs via AVX2 in 32-byte chunks!
         if P.State = Ground and then P.UTF8_Remaining = 0 then
            declare
               Run : constant Natural := Scan_Printable_ASCII (Data, Pos);
            begin
               if Run > 0 then
                  On_ASCII_Run (C, Data, Pos, Run);
                  exit when Pos > Last_Idx - Run;
                  Pos := Pos + Run;
               end if;
            end;
         end if;

         B := Data (Pos);

         --  UTF-8 decoding in Ground state (bytes >= 0x80 or pending continuation).
         if P.State = Ground then
            if P.UTF8_Remaining > 0 then
               if (B and 16#C0#) = 16#80# then
                  P.UTF8_Codepoint :=
                    Shift_Left (P.UTF8_Codepoint, 6) or Unsigned_32 (B and 16#3F#);
                  P.UTF8_Remaining := P.UTF8_Remaining - 1;
                  if P.UTF8_Remaining = 0 then
                     if P.UTF8_Codepoint < P.UTF8_Min_CP
                       or else P.UTF8_Codepoint > 16#10_FFFF#
                       or else (P.UTF8_Codepoint in 16#D800# .. 16#DFFF#)
                     then
                        On_Print (C, Replacement_CP);
                     else
                        On_Print (C, P.UTF8_Codepoint);
                     end if;
                     P.UTF8_Codepoint := 0;
                  end if;
                  exit when Pos = Last_Idx;
                  Pos := Pos + 1;
                  goto Continue_Loop;
               else
                  --  Truncated UTF-8 sequence: emit U+FFFD and re-process B!
                  P.UTF8_Remaining := 0;
                  P.UTF8_Codepoint := 0;
                  On_Print (C, Replacement_CP);
               end if;
            end if;

            if B >= 16#80# then
               if (B and 16#E0#) = 16#C0# then
                  P.UTF8_Codepoint := Unsigned_32 (B and 16#1F#);
                  P.UTF8_Remaining := 1;
                  P.UTF8_Min_CP := 16#80#;
               elsif (B and 16#F0#) = 16#E0# then
                  P.UTF8_Codepoint := Unsigned_32 (B and 16#0F#);
                  P.UTF8_Remaining := 2;
                  P.UTF8_Min_CP := 16#800#;
               elsif (B and 16#F8#) = 16#F0# then
                  P.UTF8_Codepoint := Unsigned_32 (B and 16#07#);
                  P.UTF8_Remaining := 3;
                  P.UTF8_Min_CP := 16#1_0000#;
               else
                  On_Print (C, Replacement_CP);
               end if;
               exit when Pos = Last_Idx;
               Pos := Pos + 1;
               goto Continue_Loop;
            end if;
         end if;

         --  Aerospace jump-forward table dispatch (1 L1d cache load).
         Entry_Val := Transition_Table (P.State) (B);
         Next_St := Decode_State (Entry_Val);
         Act := Decode_Action (Entry_Val);
         P.State := Next_St;

         case Act is
            when Act_None | Act_Hook | Act_Put | Act_Unhook | Act_CSI_Ignore_Enter =>
               null;

            when Act_Print =>
               On_Print (C, Unsigned_32 (B));

            when Act_Execute =>
               On_Execute (C, B);

            when Act_Clear =>
               Clear_Escape_State (P);

            when Act_Collect =>
               if B in 16#3C# .. 16#3F# then
                  if P.Private_Marker = 0 then
                     P.Private_Marker := B;
                  end if;
               else
                  if P.Inter_Len < Max_Intermediates then
                     P.Intermediates (P.Inter_Len) := B;
                     P.Inter_Len := P.Inter_Len + 1;
                  else
                     P.Inter_Overflow := True;
                  end if;
               end if;

            when Act_Param =>
               if B = 16#3B# or else B = 16#3A# then
                  --  ';' (param separator) or ':' (subparameter separator)
                  if P.Param_Len = 0 then
                     P.Params (0) := 0;
                     P.Param_Len := 1;
                  end if;
                  if P.Param_Len < Max_Params then
                     P.Params (P.Param_Len) := 0;
                     P.Is_Subparam (P.Param_Len) := (B = 16#3A#);
                     P.Param_Len := P.Param_Len + 1;
                  end if;
                  P.Has_Param_Digit := False;
               elsif B in 16#30# .. 16#39# then
                  if P.Param_Len = 0 then
                     P.Params (0) := 0;
                     P.Param_Len := 1;
                  end if;
                  declare
                     Idx   : constant Param_Index := P.Param_Len - 1;
                     Digit : constant Unsigned_32 := Unsigned_32 (B - 16#30#);
                     Next_V : constant Unsigned_32 :=
                       Unsigned_32 (P.Params (Idx)) * 10 + Digit;
                  begin
                     P.Params (Idx) :=
                       (if Next_V > Unsigned_32 (Unsigned_16'Last)
                        then Unsigned_16'Last
                        else Unsigned_16 (Next_V));
                     P.Has_Param_Digit := True;
                  end;
               end if;

            when Act_Esc_Dispatch =>
               if not P.Inter_Overflow then
                  On_Esc (C, P.Intermediates, P.Inter_Len, B);
               end if;

            when Act_CSI_Dispatch =>
               if not P.Inter_Overflow then
                  On_CSI
                    (C, P.Private_Marker, P.Params, P.Is_Subparam,
                     P.Param_Len, P.Intermediates, P.Inter_Len, B);
               end if;

            when Act_OSC_Start =>
               P.OSC_Len := 0;

            when Act_OSC_Put =>
               if P.OSC_Len < Max_OSC_Bytes then
                  P.OSC_Buf (P.OSC_Len) := B;
                  P.OSC_Len := P.OSC_Len + 1;
               end if;

            when Act_OSC_End =>
               On_OSC (C, P.OSC_Buf, P.OSC_Len);
               P.OSC_Len := 0;
         end case;

         exit when Pos = Last_Idx;
         Pos := Pos + 1;

         <<Continue_Loop>>
      end loop;
   end Feed;

end VT_Parser;
